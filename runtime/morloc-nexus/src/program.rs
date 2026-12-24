//! The command line this process runs, and the program embedded in it, if any.

use std::sync::OnceLock;

/// Prepares the program's Rust code and returns its `PoolConfig`.
pub type StartPool = extern "C" fn() -> *const std::ffi::c_void;

struct Embedded {
    manifest: &'static str,
    pool: Option<StartPool>,
}

static EMBEDDED: OnceLock<Embedded> = OnceLock::new();
static ARGS: OnceLock<Vec<String>> = OnceLock::new();

/// Stands for the embedded manifest wherever a manifest path does. The NUL
/// keeps any argument or file name from being equal to it.
const SELF_TARGET: &str = "\0self";

/// SOLO-5: make this process the run of one program, whose manifest is
/// `manifest` and whose Rust code, if it has any, `pool` starts. The whole
/// command line is that program's. Called before [`crate::nexus_main`].
pub fn embed(manifest: &'static str, pool: Option<StartPool>) {
    assert!(ARGS.get().is_none(), "the command line was read before the program was embedded");
    if EMBEDDED.set(Embedded { manifest, pool }).is_err() {
        panic!("a second program was embedded");
    }
}

pub(crate) fn is_embedded() -> bool {
    EMBEDDED.get().is_some()
}

/// The command line as the nexus reads it: `<exe> <mode> <target> ...`.
pub(crate) fn args() -> &'static [String] {
    ARGS.get_or_init(|| effective(std::env::args().collect(), is_embedded()))
}

fn effective(mut given: Vec<String>, embedded: bool) -> Vec<String> {
    if embedded {
        if given.is_empty() {
            given.push(String::new());
        }
        given.splice(1..1, ["run".to_string(), SELF_TARGET.to_string()]);
    }
    given
}

/// The embedded program's manifest when `target` stands for it.
pub(crate) fn embedded_manifest(target: &str) -> Option<&'static str> {
    if target == SELF_TARGET { EMBEDDED.get().map(|e| e.manifest) } else { None }
}

/// What starts the embedded program's Rust code, if it has any.
pub(crate) fn embedded_pool() -> Option<StartPool> {
    EMBEDDED.get().and_then(|e| e.pool)
}

/// The name an embedded program was started by.
pub(crate) fn embedded_name() -> Option<String> {
    if is_embedded() { args().first().filter(|a| !a.is_empty()).cloned() } else { None }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn line(args: &[&str]) -> Vec<String> {
        args.iter().map(|a| a.to_string()).collect()
    }

    // SOLO-5: no first argument has a meaning of its own.
    #[test]
    fn every_argument_of_an_embedded_program_is_the_programs() {
        for first in ["--version", "--build-id", "sweep-run", "daemon", "view", "-h"] {
            let got = effective(line(&["./prog", first, "x"]), true);
            assert_eq!(got, line(&["./prog", "run", SELF_TARGET, first, "x"]));
        }
        assert_eq!(effective(line(&["./prog"]), true), line(&["./prog", "run", SELF_TARGET]));
        assert_eq!(effective(Vec::new(), true), line(&["", "run", SELF_TARGET]));
        assert_eq!(effective(line(&["nexus", "--version"]), false), line(&["nexus", "--version"]));
    }
}
