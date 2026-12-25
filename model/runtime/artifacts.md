# Build artifacts

What `morloc make` produces and how the nexus finds it.

### ART-1 A build lives in `<key>-build/` beside the program's sources
Status: draft

The key is `--name`, else `-o`, else the source basename (for an install, the
module name). The directory holds a `.morloc-build` marker, `manifest.json`,
`envspec.json` and `pools/<lang>/`. Interpreted pools load user sources from
the directory that contains the build directory, so the two move together.
No absolute build path is recorded.

### ART-2 A rebuild never removes a directory that is not a Morloc build
Status: draft

An existing `<key>-build` is replaced only if it is a real directory (not a
symlink) carrying the marker.

### ART-3 A failed build leaves the previous build in place
Status: draft

### ART-4 A launcher declares its manifest on a `# morloc-manifest: ` line
Status: implemented
Checked by: resolves_absolute_wrapper_to_manifest_path, resolves_self_relative_wrapper_against_its_own_directory, resolves_a_launcher_through_file_links_against_the_launchers_directory, resolves_bare_manifest_to_itself, a_declared_absolute_path_ignores_the_launcher_directory, golden:launcher-location

A relative path resolves against the launcher's directory. Every nexus mode
that names a program accepts a launcher or a manifest path.

### ART-5 The nexus accepts only a manifest from its own Morloc version
Status: implemented
Checked by: test_version_mismatch_rejected

`build.morloc_version` must equal the nexus version exactly; otherwise the
nexus refuses with a message to rebuild. This, not MORLOC_ABI_VERSION,
decides whether a program runs on an installed runtime: a program carries
its pool code and calls into the language bindings, the manifest shape and
the schema and layout rules, none of which the ABI version covers. Unknown
keys are ignored. The nexus accepts the morloc-manifest crate's version;
`morloc-nexus --version` reports the morloc-nexus crate's. Init holds both
to the compiler's (SHIM-7).

### ART-6 A program holds the Rust pool its own build compiled
Status: implemented
Checked by: rust-cache:own-code, rust-cache:same-hash

Builds share the cargo cache under the state root, may run at once, may have
equal paths (every container mounts its project at `/work`), and may be
killed at any point. Cargo tells crates in one cache apart by name and judges
them by file time, so the pool crate's name is random and drawn for each
build. It enters neither the pool hash, which would change the program's
cache keys at every build, nor the environment lock.

### ART-7 The shared cargo cache keeps dependencies, not pools
Status: implemented
Checked by: rust-cache:nothing-left

A build moves its pool out of the cache and removes the rest of what the pool
crate left there, whether or not it succeeded. No later build could use it.
The environment lock holds only crates that have a source to be fetched from,
so nothing in it belongs to one program.

### ART-8 A Rust pool links the local crates as they are when it is built
Status: implemented
Checked by: rust-cache:own-crates, rust-cache:crates-removed, rust-cache:guard

A crate read from a path (`local-deps`, and the path dependencies of such a
crate) is to cargo its name, version and path, and is built again only if a
file is newer than the last build. Another project's crate at the same path,
or older files put in place of newer ones, would pass for the crate built
before. So every such crate gets a compiler flag drawn for the build, which
makes it one no other build has, with its build script and macros. It is
compiled anew at every build. Which crates these are is read from cargo's own
resolution, not from `package.yaml`. The messages of the build itself are
then checked, not that list again: if cargo took any crate read from a path
from the cache, or did not say what it built, the build fails. Morloc's own crates are left out: SHIM-6
and SHIM-8 keep those current.

What the build made of these crates is of no use to another and is removed
when it ends, as the pool is. Only the files cargo reports for this build
are, so other builds of a crate with the same name stay. A crate must
therefore embed what its build script generates (`include_bytes!`, not a file
opened at run time from `OUT_DIR`).
