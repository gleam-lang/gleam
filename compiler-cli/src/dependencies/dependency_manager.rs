// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2025 The Gleam contributors

use ecow::EcoString;
use futures::future;
use gleam_core::{
    Error, Result,
    audit::Audit,
    build::{Mode, Telemetry},
    config::PackageConfig,
    dependency, hex,
    manifest::{Manifest, ManifestPackage, ManifestPackageSource, PackageChanges, Resolved},
    paths::ProjectPaths,
    requirement::Requirement,
};
use std::{
    collections::{HashMap, HashSet},
    time::Instant,
};

use crate::{
    build_lock::BuildLock,
    dependencies::{pretty_print_major_versions_available, write_manifest_to_disc},
};

use super::{
    CheckMajorVersions, LocalPackages, UseManifest, add_missing_packages, hex_downloader,
    is_same_requirements, path_dependency_configs_unchanged, provide_git_package,
    provide_local_package, read_manifest_from_disc, remove_extra_packages, unlock_packages,
    verified_releases,
};

/// Verifies that all specified packages exist in the manifest.
pub fn ensure_packages_exist_locally(manifest: &Manifest, packages: &[EcoString]) -> Result<()> {
    let missing_packages: Vec<EcoString> = packages
        .iter()
        .filter(|package_name| !manifest.packages.iter().any(|p| &p.name == *package_name))
        .cloned()
        .collect();

    if !missing_packages.is_empty() {
        return Err(Error::PackagesToUpdateNotExist {
            packages: missing_packages,
        });
    }
    Ok(())
}

pub struct DependencyManagerConfig {
    // If `Yes` we read the manifest from disc. If not set then we ignore any
    // manifest which will result in the latest versions of the dependency
    // packages being resolved (not the locked ones).
    pub use_manifest: UseManifest,
    /// When set to `Yes`, the cli will check for major version updates of direct dependencies and
    /// print them to the console if the major versions are not upgradeable due to constraints.
    pub check_major_versions: CheckMajorVersions,
}

impl DependencyManagerConfig {
    pub fn into_dependency_manager<Telem: Telemetry, P: dependency::PackageFetcher>(
        self,
        package_fetcher: P,
        telemetry: Telem,
        mode: Mode,
    ) -> DependencyManager<Telem, P> {
        DependencyManager {
            package_fetcher,
            telemetry,

            mode,
            use_manifest: self.use_manifest,
            check_major_versions: self.check_major_versions,
        }
    }
}

pub struct DependencyManager<Telem, P> {
    package_fetcher: P,
    mode: Mode,
    use_manifest: UseManifest,
    telemetry: Telem,
    check_major_versions: CheckMajorVersions,
}

impl<Telem, P> DependencyManager<Telem, P>
where
    P: dependency::PackageFetcher,
    Telem: Telemetry,
{
    /// Resolve the dependency versions used by a package.
    ///
    /// If the `use_manifest` configuration was set to `false` then it'll always resolve all the
    /// versions, even if there are already versions locked in the manifest.
    pub fn resolve_versions(
        &self,
        paths: &ProjectPaths,
        config: &PackageConfig,
        packages_to_update: Vec<EcoString>,
    ) -> Result<Resolved> {
        // If there's no manifest then the only thing we can do is attempt to update the versions.
        if !paths.manifest().exists() {
            tracing::debug!("manifest_not_present");
            let (manifest, packages_needing_metadata) =
                self.perform_version_resolution(paths, config, None, None, Vec::new())?;
            ensure_packages_exist_locally(&manifest, &packages_to_update)?;
            return Ok(Resolved::all_added(manifest, packages_needing_metadata));
        }

        let existing_manifest = read_manifest_from_disc(paths)?;
        ensure_packages_exist_locally(&existing_manifest, &packages_to_update)?;

        // If we have been asked not to use the manifest then
        let (requirements_changed, manifest_for_resolver) = match self.use_manifest {
            UseManifest::No => (true, None),
            UseManifest::Yes => {
                let config_dependencies = config.all_direct_dependencies()?;
                let same_requirements = is_same_requirements(
                    &existing_manifest.requirements,
                    &config_dependencies,
                    paths.root(),
                )?;

                // If the manifest is to be used and the requirements have not changed then there's
                // no point in performing resolution, it'll always result in the same versions
                // already specified in the manifest.
                if packages_to_update.is_empty()
                    && same_requirements
                    && path_dependency_configs_unchanged(&config_dependencies, paths)?
                {
                    return Ok(Resolved::no_change(existing_manifest));
                }

                // Otherwise, use the manifest to inform resolution.
                (!same_requirements, Some(&existing_manifest))
            }
        };

        tracing::debug!("manifest_outdated");
        let (new_manifest, packages_needing_metadata) = self.perform_version_resolution(
            paths,
            config,
            manifest_for_resolver,
            Some(&existing_manifest),
            packages_to_update,
        )?;
        Ok(Resolved {
            package_changes: PackageChanges::between_manifests(&existing_manifest, &new_manifest),
            manifest: new_manifest,
            requirements_changed,
            packages_needing_metadata,
        })
    }

    fn populate_hex_metadata(
        &self,
        runtime: &tokio::runtime::Handle,
        downloader: &hex::Downloader,
        packages: &mut [ManifestPackage],
        packages_needing_metadata: &HashSet<EcoString>,
    ) -> Result<()> {
        let metadata = runtime.block_on(future::try_join_all(
            packages
                .iter_mut()
                .filter(|package| packages_needing_metadata.contains(&package.name))
                .map(|package| async move {
                    let meta = downloader.read_release_meta(package).await?;
                    Ok::<_, Error>((package, meta))
                }),
        ))?;
        for (package, meta) in metadata {
            package.otp_app = Some(meta.app);
            package.build_tools = meta.build_tools;
        }
        Ok(())
    }

    pub fn resolve_and_download_versions(
        &self,
        runtime: &tokio::runtime::Handle,
        paths: &ProjectPaths,
        new_package: Option<(Vec<(EcoString, Requirement)>, bool)>,
        packages_to_update: Vec<EcoString>,
    ) -> Result<Manifest> {
        let span = tracing::info_span!("download_deps");
        let _enter = span.enter();

        // We do this before acquiring the build lock so that we don't create the
        // build directory if there is no gleam.toml
        crate::config::ensure_config_exists(paths)?;

        let lock = BuildLock::new_packages(paths)?;
        let _guard = lock.lock(&self.telemetry);

        // Read the project config
        let mut config = crate::config::read(paths.root_config())?;
        let project_name = config.name.clone();

        // Insert the new packages to add, if there's any
        match new_package {
            Some((packages_to_add, false)) => {
                let mut already_existing_dev_packages = vec![];
                for (package, requirement) in packages_to_add {
                    if config.dev_dependencies.contains_key(&package) {
                        already_existing_dev_packages.push(package);
                    } else {
                        _ = config.dependencies.insert(package, requirement);
                    }
                }

                // If a dependency we want to add is a dev dependency already,
                // then we want the whole process to fail and show an error
                // message explaining why.
                if !already_existing_dev_packages.is_empty() {
                    return Err(Error::AddedDependenciesAreAlreadyDevDependencies {
                        packages: already_existing_dev_packages,
                    });
                }
            }

            Some((packages_to_add, true)) => {
                let mut already_existing_packages = vec![];

                for (package, requirement) in packages_to_add {
                    match config.dependencies.get(&package) {
                        // If the package exists already as a regular dependency
                        // and it has the exact same requirement, then we can safely
                        // ignore it. For example, we might have ran `gleam add wibble@1`
                        // and later on run `gleam add wibble@1 --dev`.
                        // This would do nothing!
                        Some(existing_requirement) if *existing_requirement == requirement => (),

                        // However, if the requirement is incompatible, we do want
                        // to show an error. We can't just silently ignore it
                        Some(_) => already_existing_packages.push(package),

                        // If the package is not a dependency already we add it.
                        None => {
                            _ = config.dev_dependencies.insert(package, requirement);
                        }
                    }
                }

                if !already_existing_packages.is_empty() {
                    return Err(Error::AddedDevDependenciesAreAlreadyDependencies {
                        packages: already_existing_packages,
                    });
                }
            }
            None => (),
        }

        // Determine what versions we need
        let mut resolved = self.resolve_versions(paths, &config, packages_to_update)?;
        let local = LocalPackages::read_from_disc(paths)?;

        let missing_packages = local.missing_local_packages(&resolved.manifest, &project_name);
        let missing_git_packages: Vec<_> = missing_packages
            .iter()
            .copied()
            .filter(|package| package.is_git())
            .cloned()
            .collect();
        let missing_hex_names: HashSet<EcoString> = missing_packages
            .iter()
            .copied()
            .filter(|package| package.is_hex())
            .map(|package| package.name.clone())
            .collect();

        let num_to_download = missing_git_packages.len() + missing_hex_names.len();
        let downloader = hex_downloader(paths);

        if !resolved.packages_needing_metadata.is_empty() {
            self.populate_hex_metadata(
                runtime,
                &downloader,
                &mut resolved.manifest.packages,
                &resolved.packages_needing_metadata,
            )?;
        }

        // Remove any packages that are no longer required due to gleam.toml changes
        remove_extra_packages(paths, &local, &resolved.manifest, &self.telemetry)?;

        // Download them from Hex to the local cache
        if num_to_download > 0 {
            self.telemetry.downloading_package("packages");
            let start = Instant::now();
            let missing_hex_packages = resolved
                .manifest
                .packages
                .iter()
                .filter(|package| missing_hex_names.contains(&package.name));
            runtime.block_on(add_missing_packages(
                paths,
                &downloader,
                missing_hex_packages,
                &missing_git_packages,
                &project_name,
            ))?;
            self.telemetry.packages_downloaded(start, num_to_download);
        }

        // Record information about the downloaded packages to the build directory.
        LocalPackages::from_manifest(&resolved.manifest).write_to_disc(paths)?;

        // If the package versions have changed then we have to record the new
        // versions and display related information to the user.
        if resolved.any_changes() {
            tracing::debug!("writing_manifest_toml");
            // Lock the new versions in manifest.toml
            write_manifest_to_disc(paths, &resolved.manifest)?;

            // Display the changes in versions to the user.
            self.telemetry
                .resolved_package_versions(&resolved.package_changes);

            // If requested to do so, check if there are major upgrades that could
            // be performed with more relaxed version requirements, and inform the
            // user if so.
            self.check_for_possible_major_version_updates(&resolved);

            // Hex also provides information about security advisories.
            // If any of the resolved package versions have advisories then
            // print a message to the user so they know to review them.
            self.security_audit_dependencies(&resolved)?;
        }

        Ok(resolved.manifest)
    }

    fn security_audit_dependencies(&self, resolved: &Resolved) -> Result<(), Error> {
        tracing::debug!("audit_manifest");
        let audit = Audit::audit_manifest(&resolved.manifest.packages, &self.package_fetcher)?;
        if audit.is_empty() {
            return Ok(());
        }
        let (count, prefix) = match audit.packages.len() {
            1 => (1, "dependency has"),
            n => (n, "dependencies have"),
        };
        eprintln!("{count} {prefix} security advisories. Run `gleam audit` for details.");
        Ok(())
    }

    fn check_for_possible_major_version_updates(&self, resolved: &Resolved) {
        tracing::debug!("check_major_versions");
        if let CheckMajorVersions::Yes = self.check_major_versions {
            let major_versions_available = dependency::check_for_major_version_updates(
                &resolved.manifest,
                &self.package_fetcher,
            );
            if !major_versions_available.is_empty() {
                eprintln!(
                    "{}",
                    pretty_print_major_versions_available(major_versions_available)
                );
            }
        }
    }

    fn perform_version_resolution(
        &self,
        project_paths: &ProjectPaths,
        config: &PackageConfig,
        locked_manifest: Option<&Manifest>,
        existing_manifest: Option<&Manifest>,
        packages_to_update: Vec<EcoString>,
    ) -> Result<(Manifest, HashSet<EcoString>), Error> {
        self.telemetry.resolving_package_versions();
        let dependencies = config.dependencies_for(self.mode)?;
        let mut locked = config.locked(locked_manifest)?;

        if !packages_to_update.is_empty() {
            unlock_packages(&mut locked, &packages_to_update, locked_manifest)?;
        }

        // Packages which are provided directly instead of downloaded from hex
        let mut provided_packages = HashMap::new();
        // The version requires of the current project
        let mut root_requirements = HashMap::new();

        // Populate the provided_packages and root_requirements maps
        for (name, requirement) in dependencies.into_iter() {
            let version = match requirement {
                Requirement::Hex { version } => version,
                Requirement::Path { path } => provide_local_package(
                    name.clone(),
                    &path,
                    project_paths.root(),
                    project_paths,
                    &mut provided_packages,
                    &mut vec![],
                )?,
                Requirement::Git { git, ref_, path } => {
                    // If this package is locked and we already resolved a commit
                    // hash for it, we want to use that hash rather than pulling
                    // the latest commit.
                    let ref_to_use = if locked.contains_key(&name)
                        && let Some(manifest) = locked_manifest
                        && let Some(package) = manifest
                            .packages
                            .iter()
                            .find(|package| package.name == name)
                        && let ManifestPackageSource::Git { commit, .. } = &package.source
                    {
                        commit
                    } else {
                        // If the package is unlocked or we haven't resolved a version yet, we use
                        // the ref specified in `gleam.toml` or via `gleam add ... --ref`.
                        &ref_
                    };

                    provide_git_package(
                        name.clone(),
                        &git,
                        ref_to_use,
                        path,
                        project_paths,
                        &mut provided_packages,
                        &mut Vec::new(),
                    )?
                }
            };
            let _ = root_requirements.insert(name, version);
        }

        // Convert provided packages into hex packages for pub-grub resolve
        let provided_hex_packages = provided_packages
            .iter()
            .map(|(name, package)| (name.clone(), package.to_hex_package(name)))
            .collect();

        let resolved = dependency::resolve_versions(
            &self.package_fetcher,
            provided_hex_packages,
            config.name.clone(),
            root_requirements.into_iter(),
            &locked,
        )?;

        let mut verified_releases =
            verified_releases(&self.package_fetcher, &resolved, &provided_packages)?;

        let existing_packages: HashMap<&str, &ManifestPackage> = existing_manifest
            .map(|manifest| {
                manifest
                    .packages
                    .iter()
                    .map(|package| (package.name.as_str(), package))
                    .collect()
            })
            .unwrap_or_default();

        let mut packages_needing_metadata = HashSet::new();
        let packages = resolved
            .into_keys()
            .map(|name| match provided_packages.get(name.as_str()) {
                Some(package) => package.to_manifest_package(name.as_str()),
                None => {
                    let release = verified_releases
                        .remove(&name)
                        .expect("verified_releases covers every resolved hex package");
                    match existing_packages.get(name.as_str()) {
                        Some(existing)
                            if existing.version == release.version
                                && existing.source == release.source =>
                        {
                            ManifestPackage {
                                otp_app: existing.otp_app.clone(),
                                build_tools: existing.build_tools.clone(),
                                ..release
                            }
                        }
                        _ => {
                            let _ = packages_needing_metadata.insert(EcoString::from(name));
                            release
                        }
                    }
                }
            })
            .collect();

        let manifest = Manifest {
            packages,
            requirements: config.all_direct_dependencies()?,
        };

        Ok((manifest, packages_needing_metadata))
    }
}
