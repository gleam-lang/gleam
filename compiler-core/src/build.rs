// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2021 The Gleam contributors

mod elixir_libraries;
mod module_loader;
mod native_file_copier;
pub mod package_compiler;
mod package_loader;
mod project_compiler;
mod telemetry;

#[cfg(test)]
mod tests;

pub use self::package_compiler::PackageCompiler;
pub use self::package_loader::StaleTracker;
pub use self::project_compiler::{Built, Options, ProjectCompiler};
pub use self::telemetry::{NullTelemetry, Telemetry};

use crate::ast::{
    self, CustomType, DefinitionLocation, TypeAst, TypedArg, TypedClauseGuard, TypedConstant,
    TypedConstantBitArraySegment, TypedConstantBitArraySegmentOption, TypedCustomType,
    TypedDefinitions, TypedExpr, TypedFunction, TypedImport, TypedModuleConstant, TypedPattern,
    TypedRecordConstructor, TypedStatement, TypedTypeAlias,
};
use crate::reference;
use crate::type_::error::Named;
use crate::type_::{Type, TypedCallArg};
use crate::{
    ast::TypedModule,
    config::PackageConfig,
    parse::extra::{Comment, ModuleExtra},
    type_,
};
use camino::Utf8PathBuf;
use clap::ValueEnum;
use ecow::EcoString;
use itertools::Itertools;
use num_traits::ToBytes;
use serde::{Deserialize, Serialize};
use src_span::SrcSpan;
use std::fmt::Debug;

use std::sync::Arc;
use std::time::SystemTime;
use std::{collections::HashMap, iter::Peekable};
use strum::{Display, EnumIter, EnumString, VariantNames};

#[derive(
    Debug,
    Serialize,
    Deserialize,
    ValueEnum,
    EnumString,
    VariantNames,
    EnumIter,
    Clone,
    Copy,
    PartialEq,
    Eq,
)]
#[strum(serialize_all = "lowercase")]
#[clap(rename_all = "lower")]
#[serde(rename_all = "lowercase")]
pub enum Target {
    #[strum(serialize = "erl")]
    #[serde(alias = "erl")]
    #[clap(alias = "erl")]
    Erlang,
    #[strum(serialize = "js")]
    #[serde(alias = "js")]
    #[clap(alias = "js")]
    JavaScript,
}

impl Target {
    pub fn as_presentable_str(&self) -> &str {
        match self {
            Target::Erlang => "Erlang",
            Target::JavaScript => "JavaScript",
        }
    }

    pub fn variant_strings() -> Vec<EcoString> {
        Self::VARIANTS.iter().map(|s| (*s).into()).collect()
    }

    /// Returns `true` if the target is [`JavaScript`].
    ///
    /// [`JavaScript`]: Target::JavaScript
    #[must_use]
    pub fn is_javascript(&self) -> bool {
        matches!(self, Self::JavaScript)
    }

    /// Returns `true` if the target is [`Erlang`].
    ///
    /// [`Erlang`]: Target::Erlang
    #[must_use]
    pub fn is_erlang(&self) -> bool {
        matches!(self, Self::Erlang)
    }
}

#[derive(Debug, PartialEq, Eq, Clone, Copy)]
/// This is used to skip compiling the root package when running the main
/// function coming from a dependency. This way a dependency can be run even
/// there's compilation errors in the root package.
///
pub enum Compile {
    /// The default compiler behaviour, compile all packages.
    ///
    All,
    /// Only compile the dependency packages, skipping the root package.
    ///
    DepsOnly,
}

#[derive(Debug, PartialEq, Eq, Clone, Copy)]
pub enum Codegen {
    All,
    DepsOnly,
    None,
}

impl Codegen {
    fn should_codegen(&self, is_root_package: bool) -> bool {
        match self {
            Codegen::All => true,
            Codegen::DepsOnly => !is_root_package,
            Codegen::None => false,
        }
    }
}

#[derive(
    Default,
    Debug,
    Serialize,
    Deserialize,
    EnumString,
    VariantNames,
    ValueEnum,
    Clone,
    Copy,
    PartialEq,
    Eq,
)]
#[clap(rename_all = "lower")]
#[serde(rename_all = "lowercase")]
#[strum(serialize_all = "lowercase")]
pub enum Runtime {
    #[strum(serialize = "node")]
    #[serde(alias = "node")]
    #[clap(alias = "node")]
    #[default]
    NodeJs,
    Deno,
    Bun,
}

impl Runtime {
    pub fn as_presentable_str(&self) -> &str {
        match self {
            Runtime::NodeJs => "NodeJS",
            Runtime::Deno => "Deno",
            Runtime::Bun => "Bun",
        }
    }
}

#[derive(Debug)]
pub enum TargetCodegenConfiguration {
    JavaScript {
        emit_typescript_definitions: bool,
        emit_source_maps: bool,
        prelude_location: Utf8PathBuf,
    },
    Erlang {
        app_file: Option<ErlangAppCodegenConfiguration>,
        output: ErlangOutput,
    },
}

/// Which Erlang format is used when compiling Gleam code for the
/// Erlang target.
#[derive(Debug, Clone, PartialEq, Copy, serde::Deserialize, serde::Serialize)]
pub enum ErlangOutput {
    /// Erlang abstract forms, using the .absr extension.
    Binary,
    /// Erlang source code, using the .erl extension.
    Textual,
}

impl TargetCodegenConfiguration {
    pub fn target(&self) -> Target {
        match self {
            Self::JavaScript { .. } => Target::JavaScript,
            Self::Erlang { .. } => Target::Erlang,
        }
    }
}

#[derive(Debug)]
pub struct ErlangAppCodegenConfiguration {
    pub include_dev_deps: bool,
    /// Some packages have a different OTP application name than their package
    /// name, as rebar3 (and Mix?) support this. The .app file must use the OTP
    /// name, not the package name.
    pub package_name_overrides: HashMap<EcoString, EcoString>,
}

#[derive(
    Debug,
    Serialize,
    Deserialize,
    Display,
    EnumString,
    VariantNames,
    EnumIter,
    Clone,
    Copy,
    PartialEq,
)]
#[strum(serialize_all = "lowercase")]
pub enum Mode {
    Dev,
    Prod,
    Lsp,
}

impl Mode {
    /// Returns `true` if the mode includes development code.
    ///
    pub fn includes_dev_code(&self) -> bool {
        match self {
            Self::Dev | Self::Lsp => true,
            Self::Prod => false,
        }
    }

    pub fn includes_dev_dependencies(&self) -> bool {
        match self {
            Mode::Dev | Mode::Lsp => true,
            Mode::Prod => false,
        }
    }
}

#[test]
fn mode_includes_dev_code() {
    assert!(Mode::Dev.includes_dev_code());
    assert!(Mode::Lsp.includes_dev_code());
    assert!(!Mode::Prod.includes_dev_code());
}

#[derive(Debug)]
pub struct Package {
    pub config: PackageConfig,
    pub modules: Vec<Module>,
    pub cached_module_names: Vec<EcoString>,
}

impl Package {
    pub fn attach_doc_and_module_comments(&mut self) {
        for module in &mut self.modules {
            module.attach_doc_and_module_comments();
        }
    }

    pub fn into_modules_hashmap(self) -> HashMap<String, Module> {
        self.modules
            .into_iter()
            .map(|m| (m.name.to_string(), m))
            .collect()
    }
}

#[derive(Debug)]
pub struct Module {
    pub name: EcoString,
    pub code: EcoString,
    pub mtime: SystemTime,
    pub input_path: Utf8PathBuf,
    pub origin: Origin,
    pub ast: TypedModule,
    pub extra: ModuleExtra,
    pub dependencies: Vec<(EcoString, SrcSpan)>,
}

#[derive(Debug)]
/// A data structure used to store all definitions in a single homogeneous
/// vector and sort them by their position in order to attach to each the right
/// documentation.
///
enum DocumentableDefinition<'a> {
    Constant(&'a mut TypedModuleConstant),
    TypeAlias(&'a mut TypedTypeAlias),
    CustomType(&'a mut TypedCustomType),
    Function(&'a mut TypedFunction),
    Import(&'a mut TypedImport),
}

impl<'a> DocumentableDefinition<'a> {
    pub fn location(&self) -> SrcSpan {
        match self {
            Self::Constant(module_constant) => module_constant.location,
            Self::TypeAlias(type_alias) => type_alias.location,
            Self::CustomType(custom_type) => custom_type.location,
            Self::Function(function) => function.location,
            Self::Import(import) => import.location,
        }
    }

    pub fn put_doc(&mut self, new_documentation: (u32, EcoString)) {
        match self {
            Self::Import(_import) => (),
            Self::Function(function) => {
                let _ = function.documentation.replace(new_documentation);
            }
            Self::TypeAlias(type_alias) => {
                let _ = type_alias.documentation.replace(new_documentation);
            }
            Self::CustomType(custom_type) => {
                let _ = custom_type.documentation.replace(new_documentation);
            }
            Self::Constant(constant) => {
                let _ = constant.documentation.replace(new_documentation);
            }
        }
    }
}

impl Module {
    pub fn erlang_name(&self) -> EcoString {
        module_erlang_name(&self.name)
    }

    /// This is where the compiled binary `.abstr` file can be found.
    pub fn compiled_erlang_path(&self) -> Utf8PathBuf {
        let mut path = Utf8PathBuf::from(&module_erlang_name(&self.name));
        assert!(path.set_extension("abstr"), "Couldn't set file extension");
        path
    }

    /// If compiling to textual Erlang files, this is where the compiled `.erl`
    /// file can be found.
    pub fn compiled_textual_erlang_path(&self) -> Utf8PathBuf {
        let mut path = Utf8PathBuf::from(&module_erlang_name(&self.name));
        assert!(path.set_extension("erl"), "Couldn't set file extension");
        path
    }

    pub fn find_node(&self, byte_index: u32) -> Option<Located<'_>> {
        self.ast.find_node(byte_index)
    }

    pub fn attach_doc_and_module_comments(&mut self) {
        // Module Comments
        self.ast.documentation = self
            .extra
            .module_comments
            .iter()
            .map(|span| Comment::from((span, self.code.as_str())).content.into())
            .collect();

        self.ast.type_info.documentation = self.ast.documentation.clone();

        // Order definitions to avoid misassociating doc comments after the
        // order has changed during compilation.
        let TypedDefinitions {
            imports,
            constants,
            custom_types,
            type_aliases,
            functions,
        } = &mut self.ast.definitions;

        let mut definitions = ((imports.iter_mut()).map(DocumentableDefinition::Import))
            .chain((constants.iter_mut()).map(DocumentableDefinition::Constant))
            .chain((custom_types.iter_mut()).map(DocumentableDefinition::CustomType))
            .chain((type_aliases.iter_mut()).map(DocumentableDefinition::TypeAlias))
            .chain((functions.iter_mut()).map(DocumentableDefinition::Function))
            .sorted_by_key(|definition| definition.location())
            .collect_vec();

        // Doc Comments
        let mut doc_comments = self.extra.doc_comments.iter().peekable();
        for definition in &mut definitions {
            let (docs_start, docs): (u32, Vec<&str>) = doc_comments_before(
                &mut doc_comments,
                &self.extra,
                definition.location().start,
                &self.code,
            );
            if !docs.is_empty() {
                let doc = docs.join("\n").into();
                definition.put_doc((docs_start, doc));
            }

            if let DocumentableDefinition::CustomType(CustomType { constructors, .. }) = definition
            {
                for constructor in constructors {
                    let (docs_start, docs): (u32, Vec<&str>) = doc_comments_before(
                        &mut doc_comments,
                        &self.extra,
                        constructor.location.start,
                        &self.code,
                    );
                    if !docs.is_empty() {
                        let doc = docs.join("\n").into();
                        constructor.put_doc((docs_start, doc));
                    }

                    for argument in constructor.arguments.iter_mut() {
                        let (docs_start, docs): (u32, Vec<&str>) = doc_comments_before(
                            &mut doc_comments,
                            &self.extra,
                            argument.location.start,
                            &self.code,
                        );
                        if !docs.is_empty() {
                            let doc = docs.join("\n").into();
                            argument.put_doc((docs_start, doc));
                        }
                    }
                }
            }
        }
    }
}

pub fn module_erlang_name(gleam_name: &EcoString) -> EcoString {
    gleam_name.replace("/", "@")
}

#[derive(Debug, Clone, PartialEq)]
pub struct UnqualifiedImport<'a> {
    pub name: &'a EcoString,
    pub module: &'a EcoString,
    pub location: &'a SrcSpan,
    /// The position of the original name. For example, in `type Wibble as
    /// Wobble`, it points to the start of `Wibble`.
    pub name_position: u32,
    pub as_name: Option<&'a EcoString>,
}

impl<'a> UnqualifiedImport<'a> {
    /// The location of the original name, excluding the potential `as ...`
    /// clause or the `type` keyword. For example, in `type Wibble as Wobble`,
    /// it covers `Wibble`.
    pub fn name_location(&self) -> SrcSpan {
        SrcSpan::new(
            self.name_position,
            self.name_position + self.name.len() as u32,
        )
    }

    /// If the import is aliased, it is the start of the alias. Otherwise, it is
    /// the start of the imported name.
    ///
    /// For example, in `type Wibble as Wobble`, the used name will start at
    /// `Wobble`. In `type Wibble`, it will start at `Wibble`.
    pub fn used_name_position(&self) -> u32 {
        match self.as_name {
            // For aliases, the location span will cover the whole of `type
            // Wibble as Wobble`.
            // So, the used name will start 6 chars (length of `Wobble`) before
            // the span ends.
            Some(as_name) => self.location.end - as_name.len() as u32,
            // For non-aliased imports, use the start of the imported name
            // location. It covers `Wibble` in `type Wibble as Wobble`.
            None => self.name_position,
        }
    }

    pub fn name_kind(&self) -> Named {
        let is_upname = match self.name.chars().next() {
            Some(c) => c.is_uppercase(),
            None => false,
        };

        if is_upname {
            Named::CustomTypeVariant
        } else {
            Named::Function
        }
    }

    pub fn is_type(&self) -> bool {
        // If the position is not at the start location then that means
        // that there is a `type` keyword before it, along with an amount of
        // whitespace and optional comments
        self.name_position != self.location.start
    }
}

/// The position of a located expression. Used to determine extra context,
/// such as whether to provide label completions if the expression is in
/// argument position.
#[derive(Debug, Clone, PartialEq)]
pub enum ExpressionPosition<'a> {
    Expression,
    ArgumentOrLabel {
        called_function: &'a TypedExpr,
        function_arguments: &'a [TypedCallArg],
    },
    /// This is for an expression that is used in a record update spread:
    /// ```gleam
    /// Wibble(..wibble, a: 1)
    /// //     ^^^^^^^^ This!
    /// ```
    UpdatedRecord {
        /// These are all the record fields that are not being updated in the
        /// update.
        unchanged_record_fields: Vec<(EcoString, Arc<Type>)>,
    },
}

#[derive(Debug, Clone, PartialEq)]
pub enum Located<'a> {
    Pattern(&'a TypedPattern),
    PatternSpread {
        spread_location: SrcSpan,
        pattern: &'a TypedPattern,
    },
    /// A prefix alias defined in a string prefix pattern:
    ///
    /// ```gleam
    /// "prefix" as alias <> suffix
    /// //       ^^^^^^^^
    /// ```
    StringPrefixPatternPrefixAlias {
        /// Start position of the name:
        /// ```gleam
        /// "prefix" as alias <> suffix
        /// //          ^
        /// ```
        name_start_position: u32,
        /// Full location of the binding:
        /// ```gleam
        /// "prefix" as alias <> suffix
        /// //      ^^^^^^^^^
        /// ```
        location: SrcSpan,
        name: &'a EcoString,
    },
    /// A suffix variable defined in a string prefix pattern:
    ///
    /// ```gleam
    /// "prefix" as alias <> suffix
    /// //                   ^^^^^^
    /// ```
    StringPrefixPatternSuffix {
        /// Location of the name:
        /// ```gleam
        /// "prefix" as alias <> suffix
        /// //                   ^^^^^^
        /// ```
        location: SrcSpan,
        name: &'a EcoString,
    },
    Statement(&'a TypedStatement),
    Expression {
        expression: &'a TypedExpr,
        position: ExpressionPosition<'a>,
    },
    VariantConstructorDefinition(&'a TypedRecordConstructor),
    FunctionBody(&'a TypedFunction),
    Arg(&'a TypedArg),
    Annotation {
        ast: &'a TypeAst,
        type_: Arc<Type>,
    },
    TypeVariable {
        name: EcoString,
        location: SrcSpan,
    },
    UnqualifiedImport(UnqualifiedImport<'a>),
    /// The label of a labelled argument in a function call.
    Label {
        location: SrcSpan,
        /// The type of the labelled argument's value (used for hover).
        field_type: Arc<Type>,
    },
    /// An argument label at its definition in a function.
    FunctionLabelDefinition {
        location: SrcSpan,
        /// The type of the argument (used for hover).
        field_type: Arc<Type>,
        label: EcoString,
        /// The name of the function this label belongs to. The function is
        /// being defined in the module being analysed, so only its name is
        /// needed.
        function_name: EcoString,
    },
    /// An argument label used in a call to a module function.
    FunctionLabelUsage {
        location: SrcSpan,
        /// The type of the labelled argument's value (used for hover).
        field_type: Arc<Type>,
        label: EcoString,
        /// The module the function this label belongs to is defined in.
        function_module: EcoString,
        /// The name of the function this label belongs to.
        function_name: EcoString,
    },
    /// A record field label at its definition in a custom type variant.
    RecordLabelDefinition {
        location: SrcSpan,
        /// The type of the field (used for hover).
        field_type: Arc<Type>,
        label: EcoString,
        /// The name of the custom type this field belongs to. The type is
        /// being defined in the module being analysed, so only its name is
        /// needed.
        type_name: EcoString,
    },
    /// A record field label used in a record constructor call or pattern, or
    /// in a record update.
    RecordLabelUsage {
        location: SrcSpan,
        /// The type of the field's value (used for hover).
        field_type: Arc<Type>,
        label: EcoString,
        /// The record type the field belongs to.
        record_type: Arc<Type>,
        /// The name of the variant the field was used with.
        variant: EcoString,
    },
    /// The label of a record field access: `record.label`.
    RecordAccessLabel {
        location: SrcSpan,
        /// The type of the field (used for hover).
        field_type: Arc<Type>,
        label: EcoString,
        /// The record type the field belongs to.
        record_type: Arc<Type>,
        /// The documentation of the field (used for hover).
        documentation: Option<EcoString>,
    },
    ModuleName {
        location: SrcSpan,
        module_name: EcoString,
        module_alias: EcoString,
        layer: ast::Layer,
    },
    Constant(&'a TypedConstant),
    ClauseGuard(&'a TypedClauseGuard),

    // A module's top level definitions
    ModuleFunction(&'a TypedFunction),
    ModuleConstant(&'a TypedModuleConstant),
    ModuleImport(&'a TypedImport),
    ModuleCustomType(&'a TypedCustomType),
    ModuleTypeAlias(&'a TypedTypeAlias),
}

impl<'a> Located<'a> {
    // Looks up the type constructor for the given type and then create the location.
    fn type_location(
        &self,
        importable_modules: &'a imbl::HashMap<EcoString, type_::ModuleInterface>,
        type_: Arc<Type>,
    ) -> Option<DefinitionLocation> {
        type_constructor_from_modules(importable_modules, type_).map(|t| DefinitionLocation {
            module: Some(t.module.clone()),
            span: t.origin,
        })
    }

    /// Looks up the location at which a label was defined, using the label
    /// definitions gathered during analysis.
    fn label_definition_location(
        &self,
        importable_modules: &'a imbl::HashMap<EcoString, type_::ModuleInterface>,
        owner: reference::LabelOwner,
        label: &EcoString,
        variant: Option<&EcoString>,
    ) -> Option<DefinitionLocation> {
        let module_name = owner.module().clone();
        let module = importable_modules.get(&module_name)?;
        let key = reference::LabelKey {
            owner,
            label: label.clone(),
        };
        let definitions = module.references.label_definitions.get(&key)?;
        // A record field can be defined in multiple variants of the same type.
        // If we know which variant the label was used with we jump to its
        // definition in that variant. Otherwise we jump to the first
        // definition. Either the label comes from a `record.field` access,
        // which works across all the variants defining it, or a function
        // which only defines labels once anyway.
        let definition = match variant {
            None => definitions.first()?,
            Some(variant) => definitions
                .iter()
                .find(|definition| definition.variant.as_ref() == Some(variant))?,
        };
        Some(DefinitionLocation {
            module: Some(module_name),
            span: definition.location,
        })
    }

    pub fn definition_location(
        &self,
        importable_modules: &'a imbl::HashMap<EcoString, type_::ModuleInterface>,
    ) -> Option<DefinitionLocation> {
        match self {
            Self::PatternSpread { .. } => None,
            Self::Pattern(pattern) => pattern.definition_location(),
            Self::StringPrefixPatternPrefixAlias {
                name_start_position,
                location,
                ..
            } => {
                let name_location = SrcSpan::new(*name_start_position, location.end);
                Some(DefinitionLocation {
                    module: None,
                    span: name_location,
                })
            }
            Self::StringPrefixPatternSuffix { location, .. } => Some(DefinitionLocation {
                module: None,
                span: *location,
            }),
            Self::Statement(statement) => statement.definition_location(),
            Self::FunctionBody(_statement) => None,
            Self::Expression { expression, .. } => expression.definition_location(),

            Self::ModuleImport(import) => Some(DefinitionLocation {
                module: Some(import.module.clone()),
                span: SrcSpan { start: 0, end: 0 },
            }),
            Self::ModuleConstant(constant) => Some(DefinitionLocation {
                module: None,
                span: constant.location,
            }),
            Self::ModuleCustomType(custom_type) => Some(DefinitionLocation {
                module: None,
                span: custom_type.location,
            }),
            Self::ModuleFunction(function) => Some(DefinitionLocation {
                module: None,
                span: function.location,
            }),
            Self::ModuleTypeAlias(type_alias) => Some(DefinitionLocation {
                module: None,
                span: type_alias.location,
            }),

            Self::VariantConstructorDefinition(record) => Some(DefinitionLocation {
                module: None,
                span: record.location,
            }),
            Self::UnqualifiedImport(import @ UnqualifiedImport { module, name, .. }) => {
                importable_modules.get(*module).and_then(|m| {
                    if import.is_type() {
                        m.types.get(*name).map(|t| DefinitionLocation {
                            module: Some((*module).clone()),
                            span: t.origin,
                        })
                    } else {
                        m.values.get(*name).map(|v| DefinitionLocation {
                            module: Some((*module).clone()),
                            span: v.definition_location().span,
                        })
                    }
                })
            }
            Self::Arg(_) => None,
            Self::Annotation { type_, .. } => self.type_location(importable_modules, type_.clone()),
            Self::Label { .. } => None,
            Self::RecordLabelUsage {
                record_type,
                label,
                variant,
                ..
            } => {
                let (module, name) = record_type.named_type_name()?;
                self.label_definition_location(
                    importable_modules,
                    reference::LabelOwner::Record { module, name },
                    label,
                    Some(variant),
                )
            }
            Self::RecordAccessLabel {
                record_type, label, ..
            } => {
                let (module, name) = record_type.named_type_name()?;
                self.label_definition_location(
                    importable_modules,
                    reference::LabelOwner::Record { module, name },
                    label,
                    None,
                )
            }
            // Already at the definition; go-to-definition jumps to itself.
            Self::RecordLabelDefinition { location, .. }
            | Self::FunctionLabelDefinition { location, .. } => Some(DefinitionLocation {
                module: None,
                span: *location,
            }),
            Self::FunctionLabelUsage {
                function_module,
                function_name,
                label,
                ..
            } => self.label_definition_location(
                importable_modules,
                reference::LabelOwner::Function {
                    module: function_module.clone(),
                    name: function_name.clone(),
                },
                label,
                None,
            ),
            Self::TypeVariable { .. } => None,
            Self::ModuleName { module_name, .. } => Some(DefinitionLocation {
                module: Some(module_name.clone()),
                span: SrcSpan::new(0, 0),
            }),
            Self::Constant(constant) => constant.definition_location(),
            Self::ClauseGuard(guard) => guard.definition_location(),
        }
    }

    pub(crate) fn type_(&self) -> Option<Arc<Type>> {
        match self {
            Located::Pattern(pattern) => Some(pattern.type_()),
            Located::StringPrefixPatternPrefixAlias { .. }
            | Located::StringPrefixPatternSuffix { .. } => Some(type_::string()),
            Located::Statement(statement) => Some(statement.type_()),
            Located::Expression { expression, .. } => Some(expression.type_()),
            Located::Arg(arg) => Some(arg.type_.clone()),
            Located::Label { field_type, .. }
            | Located::RecordLabelDefinition { field_type, .. }
            | Located::RecordLabelUsage { field_type, .. }
            | Located::RecordAccessLabel { field_type, .. }
            | Located::FunctionLabelDefinition { field_type, .. }
            | Located::FunctionLabelUsage { field_type, .. } => Some(field_type.clone()),
            Located::Annotation { type_, .. } => Some(type_.clone()),
            Located::Constant(constant) => Some(constant.type_()),
            Located::ClauseGuard(guard) => Some(guard.type_()),

            Located::PatternSpread { .. }
            | Located::ModuleConstant(_)
            | Located::ModuleCustomType(_)
            | Located::ModuleFunction(_)
            | Located::ModuleImport(_)
            | Located::ModuleTypeAlias(_)
            | Located::VariantConstructorDefinition(_)
            | Located::FunctionBody(_)
            | Located::UnqualifiedImport(_)
            | Located::ModuleName { .. }
            | Located::TypeVariable { .. } => None,
        }
    }

    pub fn type_definition_locations(
        &self,
        importable_modules: &imbl::HashMap<EcoString, type_::ModuleInterface>,
    ) -> Option<Vec<DefinitionLocation>> {
        let type_ = self.type_()?;
        Some(type_to_definition_locations(type_, importable_modules))
    }
}

/// Returns the locations of all the types that one could reach starting from
/// the given type (included). This includes all types that are part of a
/// tuple/function type or that are used as args in a named type.
///
/// For example, given this type `Dict(Int, #(Wibble, Wobble))` all the
/// "reachable" include: `Dict`, `Int`, `Wibble` and `Wobble`.
///
/// This is what powers the "go to type definition" capability of the language
/// server.
///
fn type_to_definition_locations(
    type_: Arc<Type>,
    importable_modules: &imbl::HashMap<EcoString, type_::ModuleInterface>,
) -> Vec<DefinitionLocation> {
    match type_.as_ref() {
        // For named types we start with the location of the named type itself
        // followed by the locations of all types they reference in their args.
        //
        // For example with a `Dict(Wibble, Wobble)` we'd start with the
        // definition of `Dict`, followed by the definition of `Wibble` and
        // `Wobble`.
        //
        Type::Named {
            module,
            name,
            arguments,
            ..
        } => {
            let Some(module) = importable_modules.get(module) else {
                return vec![];
            };

            let Some(type_) = module.get_importable_type(name) else {
                return vec![];
            };

            let mut locations = vec![DefinitionLocation {
                module: Some(module.name.clone()),
                span: type_.origin,
            }];
            for argument in arguments {
                locations.extend(type_to_definition_locations(
                    argument.clone(),
                    importable_modules,
                ));
            }
            locations
        }

        // For fn types we just get the locations of their arguments and return
        // type.
        //
        Type::Fn { arguments, return_ } => arguments
            .iter()
            .flat_map(|argument| type_to_definition_locations(argument.clone(), importable_modules))
            .chain(type_to_definition_locations(
                return_.clone(),
                importable_modules,
            ))
            .collect_vec(),

        // In case of a var we just follow it and get the locations of the type
        // it points to.
        //
        Type::Var { type_ } => match type_.borrow().clone() {
            type_::TypeVar::Unbound { .. } | type_::TypeVar::Generic { .. } => vec![],
            type_::TypeVar::Link { type_ } => {
                type_to_definition_locations(type_, importable_modules)
            }
        },

        // In case of tuples we get the locations of the wrapped types.
        //
        Type::Tuple { elements } => elements
            .iter()
            .flat_map(|element| type_to_definition_locations(element.clone(), importable_modules))
            .collect_vec(),
    }
}

// Looks up the type constructor for the given type
pub fn type_constructor_from_modules(
    importable_modules: &imbl::HashMap<EcoString, type_::ModuleInterface>,
    type_: Arc<Type>,
) -> Option<&type_::TypeConstructor> {
    let type_ = type_::collapse_links(type_);
    match type_.as_ref() {
        Type::Named { name, module, .. } => importable_modules
            .get(module)
            .and_then(|i| i.types.get(name)),
        Type::Fn { .. } | Type::Var { .. } | Type::Tuple { .. } => None,
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub enum Origin {
    Src,
    Test,
    Dev,
}

impl Origin {
    /// Returns `true` if the origin is [`Src`].
    ///
    /// [`Src`]: Origin::Src
    #[must_use]
    pub fn is_src(&self) -> bool {
        matches!(self, Self::Src)
    }

    /// Returns `true` if the origin is [`Test`].
    ///
    /// [`Test`]: Origin::Test
    #[must_use]
    pub fn is_test(&self) -> bool {
        matches!(self, Self::Test)
    }

    /// Returns `true` if the origin is [`Dev`].
    ///
    /// [`Dev`]: Origin::Dev
    #[must_use]
    pub fn is_dev(&self) -> bool {
        matches!(self, Self::Dev)
    }

    /// Name of the folder containing the origin.
    #[must_use]
    pub fn folder_name(&self) -> &str {
        match self {
            Origin::Src => "src",
            Origin::Test => "test",
            Origin::Dev => "dev",
        }
    }
}

fn doc_comments_before<'a>(
    doc_comments_spans: &mut Peekable<impl Iterator<Item = &'a SrcSpan>>,
    extra: &ModuleExtra,
    byte: u32,
    src: &'a str,
) -> (u32, Vec<&'a str>) {
    let mut comments = vec![];
    let mut comment_start = u32::MAX;
    while let Some(SrcSpan { start, end }) = doc_comments_spans.peek() {
        if start > &byte {
            break;
        }
        if extra.has_comment_between(*end, byte) {
            // We ignore doc comments that come before a regular comment.
            _ = doc_comments_spans.next();
            continue;
        }
        let comment = doc_comments_spans
            .next()
            .expect("Comment before accessing next span");

        if comment.start < comment_start {
            comment_start = comment.start;
        }

        comments.push(Comment::from((comment, src)).content)
    }
    (comment_start, comments)
}

#[derive(Debug, PartialEq, Clone, Copy, Serialize, Deserialize)]
pub struct SourceFingerprint(u64);

impl SourceFingerprint {
    pub fn new(source: &str) -> Self {
        SourceFingerprint(xxhash_rust::xxh3::xxh3_64(source.as_bytes()))
    }

    pub fn to_numerical_string(&self) -> String {
        self.0.to_string()
    }
}

#[derive(Debug, PartialEq, Eq, Clone, Copy, Serialize, Deserialize)]
/// A fingerprint of a module's public api, it will only change if the module's
/// public api changes.
pub struct ApiFingerprint(u64);

impl ApiFingerprint {
    pub fn new(typed_definitions: &TypedDefinitions) -> Self {
        ApiFingerprint(hash_module_public_api(typed_definitions))
    }
}

const CONSTANT_TAG: u8 = 0;
const CUSTOM_TYPE_TAG: u8 = 1;
const TYPE_ALIAS_TAG: u8 = 2;
const FUNCTION_TAG: u8 = 3;
const DEPRECATED_TAG: u8 = 4;
const NOT_DEPRECATED_TAG: u8 = 5;
const NAMED_TYPE_TAG: u8 = 6;
const TUPLE_TYPE_TAG: u8 = 7;
const FN_TYPE_TAG: u8 = 8;
const UNBOUND_TYPE_TAG: u8 = 9;
const GENERIC_TYPE_TAG: u8 = 10;
const IMPLEMENTATIONS_TAG: u8 = 11;
const CONSTANT_INT_TAG: u8 = 12;
const CONSTANT_FLOAT_TAG: u8 = 13;
const CONSTANT_STRING_TAG: u8 = 14;
const CONSTANT_TUPLE_TAG: u8 = 15;
const CONSTANT_LIST_TAG: u8 = 16;
const CONSTANT_RECORD_TAG: u8 = 17;
const CONSTANT_BIT_ARRAY_TAG: u8 = 18;
const CONSTANT_BINARY_OPERATOR_TAG: u8 = 19;
const CONSTANT_CONSTRUCTOR_LOCAL_VAR_TAG: u8 = 20;
const CONSTANT_CONSTRUCTOR_MODULE_FN_TAG: u8 = 21;
const CONSTANT_CONSTRUCTOR_RECORD_TAG: u8 = 22;
const CONSTANT_BIT_ARRAY_SEGMENT_TAG: u8 = 23;
const CONSTANT_INVALID_TAG: u8 = 24;
const CONSTANT_TODO_TAG: u8 = 25;

fn hash_module_public_api(definitions: &TypedDefinitions) -> u64 {
    let mut hasher = xxhash_rust::xxh3::Xxh3Builder::new().build();

    let TypedDefinitions {
        imports: _,
        constants,
        custom_types,
        type_aliases,
        functions,
    } = definitions;

    // When computing the hash of a module we want to go over all the
    // definitions in a fixed order. We go over each definition in alphabetical
    // order so that just moving things around in a module doesn't break the
    // fingerprinting!
    //
    // ```gleam
    // pub const a = 1
    // pub const b = "wibble"
    // ```
    //
    // Will be the same as:
    //
    // ```gleam
    // pub const b = "wibble"
    // pub const a = 1
    // ```
    //

    for constant in constants.iter().sorted_by_key(|constant| &constant.name) {
        let TypedModuleConstant {
            documentation: _,
            name_location: _,
            annotation: _,
            location: _,
            implementations,
            deprecation,
            publicity,
            type_,
            value,
            name,
        } = constant;

        // Only a change in importable constants means we'll have to recompile
        // the module as other modules depending on it might break.
        if !publicity.is_importable() {
            continue;
        }

        hasher.update(&[CONSTANT_TAG]);
        hasher.update(name.as_bytes());
        hash_implementations(&mut hasher, implementations);
        hash_deprecation(&mut hasher, deprecation);
        hash_type(&mut hasher, type_);
        hash_constant_value(&mut hasher, value);
    }

    for custom_type in custom_types.iter().sorted_by_key(|type_| &type_.name) {
        let TypedCustomType {
            external_javascript: _,
            typed_parameters: _,
            external_erlang: _,
            name_location: _,
            documentation: _,
            end_position: _,
            location: _,
            constructors,
            deprecation,
            parameters,
            publicity,
            opaque,
            name,
        } = custom_type;

        if !publicity.is_importable() {
            continue;
        }

        // The name and number of type parameters of a custom type is always
        // part of its public api.
        hasher.update(&[CUSTOM_TYPE_TAG]);
        hasher.update(name.as_bytes());
        hash_deprecation(&mut hasher, deprecation);
        hasher.update(&parameters.len().to_be_bytes());

        // We need to keep track if the type is opaque or not.
        hasher.update(&[if *opaque { 0 } else { 1 }]);

        // But its constructors are part of the public api only if the type is
        // not opaque!
        if *opaque {
            continue;
        }
        // The order of constructors doesn't matter, so we go over them in
        // alphabetical order, like with definitions.
        for variant in constructors
            .iter()
            .sorted_by_key(|constructor| &constructor.name)
        {
            hasher.update(variant.name.as_bytes());
            // The order of the arguments is part of the constructor's public
            // api, so we must go over those in the order in which they are
            // defined!
            for argument in &variant.arguments {
                // Argument labels are part of the public api!
                if let Some((_, label)) = &argument.label {
                    hasher.update(label.as_bytes());
                }
                hash_type(&mut hasher, &argument.type_)
            }
        }
    }

    for alias in type_aliases.iter().sorted_by_key(|alias| &alias.alias) {
        let TypedTypeAlias {
            name_location: _,
            documentation: _,
            location: _,
            type_ast: _,
            deprecation,
            parameters,
            publicity,
            alias,
            type_,
        } = alias;

        if !publicity.is_importable() {
            continue;
        }

        hasher.update(&[TYPE_ALIAS_TAG]);
        hasher.update(alias.as_bytes());
        hash_deprecation(&mut hasher, deprecation);
        hasher.update(&parameters.len().to_be_bytes());
        hash_type(&mut hasher, type_)
    }

    for function in functions.iter().sorted_by_key(|function| &function.name) {
        let ast::Function {
            external_javascript: _,
            return_annotation: _,
            external_erlang: _,
            documentation: _,
            end_position: _,
            body_start: _,
            location: _,
            purity: _,
            body: _,
            implementations,
            return_type,
            deprecation,
            arguments,
            publicity,
            name,
        } = function;

        if !publicity.is_importable() {
            continue;
        }

        let (_, name) = name.as_ref().expect("module function with no name");
        hasher.update(&[FUNCTION_TAG]);
        hasher.update(name.as_bytes());
        hash_implementations(&mut hasher, implementations);
        hash_deprecation(&mut hasher, deprecation);

        // The order of the arguments is part of the function's public api, so
        // we must go over those in the order in which they are defined!
        for argument in arguments {
            // Labels are part of the public api of a function, so those need
            // to end up in the hash!
            match &argument.names {
                ast::ArgNames::LabelledDiscard { label, .. }
                | ast::ArgNames::NamedLabelled { label, .. } => hasher.update(label.as_bytes()),
                ast::ArgNames::Discard { .. } | ast::ArgNames::Named { .. } => (),
            }
            hash_type(&mut hasher, &argument.type_)
        }
        hash_type(&mut hasher, return_type);
    }

    hasher.digest()
}

fn hash_constant_value(hasher: &mut xxhash_rust::xxh3::Xxh3, value: &TypedConstant) {
    match value {
        ast::Constant::Int { int_value, .. } => {
            hasher.update(&[CONSTANT_INT_TAG]);
            hasher.update(&int_value.to_be_bytes())
        }
        ast::Constant::Float { float_value, .. } => {
            hasher.update(&[CONSTANT_FLOAT_TAG]);
            hasher.update(&float_value.value().to_be_bytes())
        }
        ast::Constant::String { value, .. } => {
            hasher.update(&[CONSTANT_STRING_TAG]);
            hasher.update(value.as_bytes())
        }
        ast::Constant::Tuple { elements, .. } => {
            hasher.update(&[CONSTANT_TUPLE_TAG]);
            for element in elements {
                hash_constant_value(hasher, element)
            }
        }
        ast::Constant::List { elements, tail, .. } => {
            hasher.update(&[CONSTANT_LIST_TAG]);
            for element in elements {
                hash_constant_value(hasher, element);
            }
            let Some(tail) = tail else { return };
            hash_constant_value(hasher, tail);
        }
        ast::Constant::Record {
            arguments,
            record_constructor,
            name,
            ..
        } => {
            hasher.update(&[CONSTANT_RECORD_TAG]);
            let type_::ValueConstructor {
                publicity: _,
                type_: _,
                deprecation,
                variant,
            } = &**record_constructor
                .as_ref()
                .expect("typed record with no constructor");

            hash_deprecation(hasher, deprecation);
            hash_constructor_variant(hasher, name, variant);
            let Some(arguments) = arguments else { return };
            hasher.update(&arguments.len().to_be_bytes());
            for argument in arguments {
                hash_constant_value(hasher, &argument.value);
            }
        }
        ast::Constant::BitArray { segments, .. } => {
            hasher.update(&[CONSTANT_BIT_ARRAY_TAG]);
            for segment in segments {
                hash_constant_bit_array_segment(hasher, segment)
            }
        }
        ast::Constant::Var {
            constructor, name, ..
        } => {
            let constructor = constructor
                .as_ref()
                .expect("typed constant var with no constructor");
            hash_constructor_variant(hasher, name, &constructor.variant);
        }

        ast::Constant::BinaryOperator {
            operator,
            left,
            right,
            ..
        } => {
            hasher.update(&[CONSTANT_BINARY_OPERATOR_TAG]);
            match operator {
                ast::BinOp::And => hasher.update(&[0]),
                ast::BinOp::Or => hasher.update(&[1]),
                ast::BinOp::Eq => hasher.update(&[2]),
                ast::BinOp::NotEq => hasher.update(&[3]),
                ast::BinOp::LtInt => hasher.update(&[4]),
                ast::BinOp::LtEqInt => hasher.update(&[5]),
                ast::BinOp::LtFloat => hasher.update(&[6]),
                ast::BinOp::LtEqFloat => hasher.update(&[7]),
                ast::BinOp::GtEqInt => hasher.update(&[8]),
                ast::BinOp::GtInt => hasher.update(&[9]),
                ast::BinOp::GtEqFloat => hasher.update(&[10]),
                ast::BinOp::GtFloat => hasher.update(&[11]),
                ast::BinOp::AddInt => hasher.update(&[12]),
                ast::BinOp::AddFloat => hasher.update(&[13]),
                ast::BinOp::SubInt => hasher.update(&[14]),
                ast::BinOp::SubFloat => hasher.update(&[15]),
                ast::BinOp::MultInt => hasher.update(&[16]),
                ast::BinOp::MultFloat => hasher.update(&[17]),
                ast::BinOp::DivInt => hasher.update(&[18]),
                ast::BinOp::DivFloat => hasher.update(&[19]),
                ast::BinOp::RemainderInt => hasher.update(&[20]),
                ast::BinOp::Concatenate => hasher.update(&[21]),
            }
            hash_constant_value(hasher, left);
            hash_constant_value(hasher, right);
        }

        // TODOs and invalid constants should result in compilation errors,
        // so the code of these modules should always be recompiled, no matter
        // the hash. We still need to be able to hash those with some
        // placeholder value in case we're asked to produce
        ast::Constant::Todo { .. } => hasher.update(&[CONSTANT_TODO_TAG]),
        ast::Constant::Invalid { .. } => hasher.update(&[CONSTANT_INVALID_TAG]),

        ast::Constant::RecordUpdate { .. } => panic!("record update should never be in typed ast"),
    }
}

fn hash_constant_bit_array_segment(
    hasher: &mut xxhash_rust::xxh3::Xxh3,
    segment: &TypedConstantBitArraySegment,
) {
    let ast::BitArraySegment { value, options, .. } = segment;
    hasher.update(&[CONSTANT_BIT_ARRAY_SEGMENT_TAG]);
    hash_constant_value(hasher, value);
    for option in options {
        hash_bit_array_option(hasher, option);
    }
}

fn hash_bit_array_option(
    hasher: &mut xxhash_rust::xxh3::Xxh3,
    option: &TypedConstantBitArraySegmentOption,
) {
    match option {
        ast::BitArrayOption::Bytes { .. } => hasher.update(&[0]),
        ast::BitArrayOption::Int { .. } => hasher.update(&[1]),
        ast::BitArrayOption::Float { .. } => hasher.update(&[2]),
        ast::BitArrayOption::Bits { .. } => hasher.update(&[3]),
        ast::BitArrayOption::Utf8 { .. } => hasher.update(&[4]),
        ast::BitArrayOption::Utf16 { .. } => hasher.update(&[5]),
        ast::BitArrayOption::Utf32 { .. } => hasher.update(&[6]),
        ast::BitArrayOption::Utf8Codepoint { .. } => hasher.update(&[7]),
        ast::BitArrayOption::Utf16Codepoint { .. } => hasher.update(&[8]),
        ast::BitArrayOption::Utf32Codepoint { .. } => hasher.update(&[9]),
        ast::BitArrayOption::Signed { .. } => hasher.update(&[10]),
        ast::BitArrayOption::Unsigned { .. } => hasher.update(&[11]),
        ast::BitArrayOption::Big { .. } => hasher.update(&[12]),
        ast::BitArrayOption::Little { .. } => hasher.update(&[13]),
        ast::BitArrayOption::Native { .. } => hasher.update(&[14]),
        ast::BitArrayOption::Size {
            value, short_form, ..
        } => {
            hasher.update(&[15]);
            hasher.update(&[if *short_form { 0 } else { 1 }]);
            hash_constant_value(hasher, value);
        }
        ast::BitArrayOption::Unit { value, .. } => {
            hasher.update(&[16]);
            hasher.update(&[*value]);
        }
    }
}

fn hash_constructor_variant(
    hasher: &mut xxhash_rust::xxh3::Xxh3,
    local_name: &EcoString,
    variant: &type_::ValueConstructorVariant,
) {
    match variant {
        type_::ValueConstructorVariant::LocalVariable { .. } => {
            hasher.update(&[CONSTANT_CONSTRUCTOR_LOCAL_VAR_TAG]);
            hasher.update(local_name.as_bytes());
        }
        type_::ValueConstructorVariant::ModuleConstant { literal, .. } => {
            hash_constant_value(hasher, literal)
        }
        type_::ValueConstructorVariant::ModuleFn { name, module, .. } => {
            hasher.update(&[CONSTANT_CONSTRUCTOR_MODULE_FN_TAG]);
            hasher.update(name.as_bytes());
            hasher.update(module.as_bytes());
        }
        type_::ValueConstructorVariant::Record { name, module, .. } => {
            hasher.update(&[CONSTANT_CONSTRUCTOR_RECORD_TAG]);
            hasher.update(name.as_bytes());
            hasher.update(module.as_bytes());
        }
    }
}

fn hash_implementations(
    hasher: &mut xxhash_rust::xxh3::Xxh3,
    implementations: &type_::expression::Implementations,
) {
    hasher.update(&[IMPLEMENTATIONS_TAG]);
    hasher.update(&[
        if implementations.supports(Target::Erlang) {
            1
        } else {
            0
        },
        if implementations.supports(Target::JavaScript) {
            1
        } else {
            0
        },
    ])
}

fn hash_deprecation(hasher: &mut xxhash_rust::xxh3::Xxh3, deprecation: &type_::Deprecation) {
    match deprecation {
        type_::Deprecation::NotDeprecated => {
            hasher.update(&[NOT_DEPRECATED_TAG]);
        }
        type_::Deprecation::Deprecated { message } => {
            hasher.update(&[DEPRECATED_TAG]);
            hasher.update(message.as_bytes());
        }
    }
}

fn hash_type(hasher: &mut xxhash_rust::xxh3::Xxh3, type_: &Type) {
    match type_ {
        Type::Named {
            inferred_variant: _,
            publicity: _,
            package,
            module,
            name,
            arguments,
        } => {
            hasher.update(&[NAMED_TYPE_TAG]);
            hasher.update(package.as_bytes());
            hasher.update(module.as_bytes());
            hasher.update(name.as_bytes());
            for argument in arguments {
                hash_type(hasher, argument);
            }
        }
        Type::Fn { arguments, return_ } => {
            hasher.update(&[FN_TYPE_TAG]);
            for argument in arguments {
                hash_type(hasher, argument);
            }
            hash_type(hasher, return_);
        }
        Type::Tuple { elements } => {
            hasher.update(&[TUPLE_TYPE_TAG]);
            for element in elements {
                hash_type(hasher, element);
            }
        }
        Type::Var { type_ } => match &*type_.borrow() {
            type_::TypeVar::Link { type_ } => hash_type(hasher, type_),
            type_::TypeVar::Unbound { id } => {
                hasher.update(&[UNBOUND_TYPE_TAG]);
                hasher.update(&id.to_be_bytes());
            }
            type_::TypeVar::Generic { id } => {
                hasher.update(&[GENERIC_TYPE_TAG]);
                hasher.update(&id.to_be_bytes());
            }
        },
    }
}

/// Like a `Result`, but the operation can partially succeed or fail.
///
#[derive(Debug)]
pub enum Outcome<T, E> {
    /// The operation was totally succesful.
    Ok(T),

    /// The operation was partially successful but there were problems.
    PartialFailure(T, E),

    /// The operation was entirely unsuccessful.
    TotalFailure(E),
}

impl<T, E> Outcome<T, E>
where
    E: Debug,
{
    #[cfg(test)]
    /// Panic if there's any errors
    pub fn unwrap(self) -> T {
        match self {
            Outcome::Ok(t) => t,
            Outcome::PartialFailure(_, errors) => panic!("Error: {:?}", errors),
            Outcome::TotalFailure(error) => panic!("Error: {:?}", error),
        }
    }

    /// Panic if there's any errors
    pub fn expect(self, e: &'static str) -> T {
        match self {
            Outcome::Ok(t) => t,
            Outcome::PartialFailure(_, errors) => panic!("{e}: {:?}", errors),
            Outcome::TotalFailure(error) => panic!("{e}: {:?}", error),
        }
    }

    pub fn into_result(self) -> Result<T, E> {
        match self {
            Outcome::Ok(t) => Ok(t),
            Outcome::PartialFailure(_, e) | Outcome::TotalFailure(e) => Err(e),
        }
    }

    pub fn map<T2>(self, f: impl FnOnce(T) -> T2) -> Outcome<T2, E> {
        match self {
            Outcome::Ok(t) => Outcome::Ok(f(t)),
            Outcome::PartialFailure(t, e) => Outcome::PartialFailure(f(t), e),
            Outcome::TotalFailure(e) => Outcome::TotalFailure(e),
        }
    }
}
