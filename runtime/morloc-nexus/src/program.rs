//! The command line this process runs, and the program embedded in it, if any.

use std::sync::OnceLock;

// SOLO-8
/// SOLO-12: before `main`, Rust's startup opens /dev/null for a closed standard
/// descriptor and aborts where there is none.
#[cfg(all(feature = "standalone", target_os = "linux"))]
#[used]
#[link_section = ".init_array"]
static FILL_DESCRIPTORS: extern "C" fn() = {
    extern "C" fn fill() {
        morloc_runtime_types::fd::fill_standard_descriptors();
    }
    fill
};

#[cfg(feature = "standalone")]
#[global_allocator]
static ALLOCATOR: mimalloc::MiMalloc = mimalloc::MiMalloc;

/// Prepares the program's Rust code and returns its `PoolConfig`.
pub type StartPool = extern "C" fn() -> *const std::ffi::c_void;

struct Embedded {
    manifest: &'static str,
    pool: Option<StartPool>,
}

static EMBEDDED: OnceLock<Embedded> = OnceLock::new();
static ARGS: OnceLock<Vec<String>> = OnceLock::new();
// Read with the arguments, before the entry leaves the environment.
static CHILD: OnceLock<bool> = OnceLock::new();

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
    ARGS.get_or_init(|| {
        let place = child_place();
        let _ = CHILD.set(place.is_some());
        effective(std::env::args().collect(), is_embedded(), place)
    })
}

/// SOLO-5: where the program goes in this process's arguments, when it is a
/// child that `child_line` made.
fn child_place() -> Option<usize> {
    if !is_embedded() {
        return None;
    }
    morloc_runtime_types::env::STANDALONE_CHILD.get().ok()??.parse().ok()
}

fn effective(mut given: Vec<String>, embedded: bool, child: Option<usize>) -> Vec<String> {
    if embedded {
        if given.is_empty() {
            given.push(String::new());
        }
        match child {
            Some(i) => given.insert(i.min(given.len()), SELF_TARGET.to_string()),
            None => drop(given.splice(1..1, ["run".to_string(), SELF_TARGET.to_string()])),
        }
    }
    given
}

/// Whether this process is the stage or an output of another's run.
pub(crate) fn is_child() -> bool {
    args();
    CHILD.get().copied().unwrap_or(false)
}

/// What stands for the embedded program in a child's arguments.
pub(crate) fn embedded_target() -> Option<&'static str> {
    is_embedded().then_some(SELF_TARGET)
}

/// SOLO-5: the arguments (without the executable) that `argv` becomes on a
/// real command line, and the environment entry that tells the child where
/// the embedded program goes in them.
pub(crate) fn child_line(argv: &[String]) -> (Vec<String>, Option<(&'static str, String)>) {
    let place = argv.iter().position(|a| a == SELF_TARGET);
    let line = argv.iter().filter(|a| *a != SELF_TARGET).cloned().collect();
    (line, place.map(|i| (morloc_runtime_types::env::STANDALONE_CHILD.name, (i + 1).to_string())))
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
            let got = effective(line(&["./prog", first, "x"]), true, None);
            assert_eq!(got, line(&["./prog", "run", SELF_TARGET, first, "x"]));
        }
        assert_eq!(effective(line(&["./prog"]), true, None), line(&["./prog", "run", SELF_TARGET]));
        assert_eq!(effective(Vec::new(), true, None), line(&["", "run", SELF_TARGET]));
        assert_eq!(effective(line(&["nexus", "--version"]), false, None), line(&["nexus", "--version"]));
    }

    // SOLO-5
    #[test]
    fn a_child_reads_the_line_its_parent_made() {
        let argv = line(&["run", "--mlc-stage", "/d", SELF_TARGET, "cmd", "--mlc-stage", "3"]);
        let (sent, entry) = child_line(&argv);
        assert!(!sent.iter().any(|a| a.contains('\0')));
        let place = entry.unwrap().1.parse().unwrap();
        let got = effective([line(&["./prog"]), sent].concat(), true, Some(place));
        assert_eq!(got, [line(&["./prog"]), argv].concat());
        assert_eq!(child_line(&line(&["run", "prog", "x"])), (line(&["run", "prog", "x"]), None));
    }
}
