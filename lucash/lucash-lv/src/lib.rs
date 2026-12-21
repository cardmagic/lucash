//! The lucash package manager: `gh:` and `git:` import specifiers, the
//! global cache, and `lucash.lock`.

pub mod base64;
pub mod bundle;
mod bundle_codec;
pub mod cache;
pub mod cli;
mod cli_project;
mod extension_manifest;
pub mod git;
pub mod head;
pub mod http;
pub mod json;
pub mod lockfile;
pub mod manifest;
pub mod merkle;
mod module_resolution;
pub mod needs;
pub mod origin;
pub mod project;
pub mod proxy;
pub mod release;
pub mod resolve;
pub mod resolved;
pub mod retract;
pub mod search;
pub mod settings;
pub mod sha256;
pub mod specifier;
pub mod std_library;
pub mod sumdb;
pub mod temporary;
pub mod tool;
pub mod tree;
pub mod version;

#[cfg(test)]
mod add_tests;
#[cfg(test)]
mod bundle_error_tests;
#[cfg(test)]
mod bundle_tests;
#[cfg(test)]
mod cache_tests;
#[cfg(test)]
mod cli_tests;
#[cfg(test)]
mod extension_sync_tests;
#[cfg(test)]
mod extension_tests;
#[cfg(test)]
mod git_tests;
#[cfg(test)]
mod head_tests;
#[cfg(test)]
mod http_tests;
#[cfg(test)]
mod json_tests;
#[cfg(test)]
mod lockfile_tests;
#[cfg(test)]
mod manifest_tests;
#[cfg(test)]
mod merkle_tests;
#[cfg(test)]
mod module_tests;
#[cfg(test)]
mod needs_tests;
#[cfg(test)]
mod origin_tests;
#[cfg(test)]
mod proxy_tests;
#[cfg(test)]
mod release_tests;
#[cfg(test)]
mod resolve_tests;
#[cfg(test)]
mod retract_tests;
#[cfg(test)]
mod search_tests;
#[cfg(test)]
mod services_tests;
#[cfg(test)]
mod settings_tests;
#[cfg(test)]
mod sha256_tests;
#[cfg(test)]
mod specifier_tests;
#[cfg(test)]
mod std_library_tests;
#[cfg(test)]
mod sumdb_error_tests;
#[cfg(test)]
mod sumdb_head_tests;
#[cfg(test)]
mod sumdb_tests;
#[cfg(test)]
mod sync_tests;
#[cfg(test)]
mod temporary_tests;
#[cfg(test)]
mod test_log;
#[cfg(test)]
mod test_mirror;
#[cfg(test)]
mod test_proxy;
#[cfg(test)]
mod test_server;
#[cfg(test)]
mod test_sum;
#[cfg(test)]
mod tool_tests;
#[cfg(test)]
mod tree_tests;
#[cfg(test)]
mod version_tests;
