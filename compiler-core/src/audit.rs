// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

#[cfg(test)]
mod tests;

use crate::{
    Error, dependency::PackageFetcher, manifest::ManifestPackage, strings::strip_ansi_escape_codes,
};
use clap::ValueEnum;
use ecow::EcoString;
use hexpm::{Release, version::Version};
use strum::{EnumString, VariantNames};

#[derive(Debug, EnumString, VariantNames, ValueEnum, Clone, Copy, PartialEq, Eq)]
pub enum AuditOutputFormat {
    Text,
    Json,
}

#[derive(Debug, Default, PartialEq, serde::Serialize, serde::Deserialize)]
pub struct Audit {
    pub packages: Vec<AuditPackage>,
}

impl Audit {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn audit_manifest(
        packages: &[ManifestPackage],
        package_fetcher: &impl PackageFetcher,
    ) -> Result<Audit, Error> {
        let mut advisories = Audit::default();

        for package in packages {
            let name = &package.name;
            let version = &package.version;

            // We can only look-up advisories information for dependencies from Hex.
            if !package.is_hex() {
                continue;
            }

            let hex_package = package_fetcher.get_package(&package.name)?;

            let Some(release) = hex_package
                .releases
                .iter()
                .find(|release| release.version == package.version)
            else {
                return Err(Error::CouldNotFindPackageVersionInHexRepo {
                    package: name.clone(),
                    version: version.clone(),
                });
            };

            advisories.record_problems(name, version, release);
        }

        Ok(advisories)
    }

    pub fn is_empty(&self) -> bool {
        self.packages.is_empty()
    }

    pub fn as_output(&self, format: AuditOutputFormat) -> String {
        match format {
            AuditOutputFormat::Text => self.as_text(),
            AuditOutputFormat::Json => self.as_json(),
        }
    }

    fn as_json(&self) -> String {
        serde_json::to_string_pretty(self).expect("JSON audit serialisation")
    }

    fn as_text(&self) -> String {
        let mut out = String::new();

        for package in &self.packages {
            for text in strip_ansi_escape_codes(package.name.as_str()) {
                out.push_str(text);
            }
            out.push(' ');
            out.push_str(package.version.to_string().as_str());

            if let Some(retirement) = package.retirement.as_ref() {
                out.push_str("\n  Retired (");
                out.push_str(retirement.reason.to_str());
                out.push_str(")\n  ");
                for text in strip_ansi_escape_codes(retirement.message.as_str()) {
                    out.push_str(text);
                }
                out.push('\n');
            }

            for advisory in &package.advisories {
                out.push_str("\n  ");
                out.push_str(&advisory.id);
                if let Some(rating) = advisory.cvss_rating.as_ref() {
                    out.push_str(" (");
                    out.push_str(rating.to_str());
                    out.push(')');
                }
                if !advisory.aliases.is_empty() {
                    let mut first = true;
                    for alias in &advisory.aliases {
                        if first {
                            first = false;
                            out.push_str("\n  aliases: ");
                        } else {
                            out.push_str(", ");
                        }
                        for text in strip_ansi_escape_codes(alias) {
                            out.push_str(text);
                        }
                    }
                }
                out.push_str("\n  ");
                for text in strip_ansi_escape_codes(&advisory.summary) {
                    out.push_str(text);
                }
                out.push_str("\n  ");
                for text in strip_ansi_escape_codes(&advisory.html_url) {
                    out.push_str(text);
                }
                out.push('\n');
            }

            out.push('\n');
        }

        // If there is nothing to show then include a reassuring message
        // as no output at all could leave the user unsure if the audit
        // has been performed successfully.
        if out.is_empty() {
            out.push_str("No security advisories or retirements found for this package.");
        }

        out
    }

    pub fn record_problems(
        &mut self,
        package: &EcoString,
        version: &Version,
        release: &Release<()>,
    ) {
        if release.retirement_status.is_none() && release.security_advisories.is_empty() {
            return;
        }

        let advisories = release
            .security_advisories
            .iter()
            .map(|advisory| SecurityAdvisory {
                id: advisory.id.clone(),
                summary: advisory.summary.clone(),
                html_url: advisory.html_url.clone(),
                cvss_rating: advisory.cvss_rating.clone(),
                aliases: advisory.aliases.clone(),
            })
            .collect();

        self.packages.push(AuditPackage {
            name: package.clone(),
            version: version.clone(),
            retirement: release.retirement_status.clone(),
            advisories,
        });
    }
}

/// A package within the audit which has some advisories or is retired.
#[derive(Debug, PartialEq, serde::Serialize, serde::Deserialize)]
pub struct AuditPackage {
    pub name: EcoString,
    pub version: Version,
    pub retirement: Option<hexpm::RetirementStatus>,
    pub advisories: Vec<SecurityAdvisory>,
}

/// A sercurity advisory, a problem!
#[derive(Debug, PartialEq, serde::Serialize, serde::Deserialize)]
pub struct SecurityAdvisory {
    /// The advisory CVE number.
    pub id: String,
    /// Human readable short description of the issue. Untrusted, comes
    /// from the author of the advisory via the CNA via Hex.
    pub summary: String,
    pub html_url: String,
    pub cvss_rating: Option<hexpm::AdvisorySeverity>,
    pub aliases: Vec<String>,
}
