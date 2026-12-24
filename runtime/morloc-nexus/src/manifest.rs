//! Manifest types -- thin re-export shim over the canonical schema
//! definitions in the `morloc-manifest` crate.
//!
//! This module exists only so that existing code in this crate (and
//! its consumers) can keep saying `crate::manifest::Manifest` without
//! caring whether the types live here or in a sibling crate. The
//! actual schema, with full doc comments and parsing logic, lives in
//! `runtime/morloc-manifest/src/lib.rs`.

pub use morloc_manifest::{
    parse_manifest, Arg, ArgParse, Check, Command,
    ActionKind, Manifest, Pool, RunLog, SourceAtom, SourceFile,
};

/// The manifest text a resolved target names: a file, or the one embedded in
/// this executable.
pub fn read_manifest_payload(target: &str) -> Result<String, String> {
    match crate::program::embedded_manifest(target) {
        Some(text) => Ok(text.to_string()),
        None => morloc_manifest::read_manifest_payload(target),
    }
}
