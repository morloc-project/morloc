// Link libmorloc.so so rustmorloc's own test/bench binaries resolve the C ABI
// symbols (shmalloc, abs2rel, make_data_packet_auto, ...). A generated pool
// links libmorloc through its own build script. An rlib carries these as
// undefined references; only executables need the link.
#[path = "../../../runtime/morloc-runtime-types/src/env.rs"]
#[allow(dead_code)]
mod env;

fn main() {
    // SOLO-9
    if std::env::var_os("CARGO_FEATURE_STANDALONE").is_some() {
        return;
    }
    let morloc_lib = env::morloc_home().expect("no morloc home: set MORLOC_HOME or HOME").join("lib").display().to_string();
    println!("cargo:rustc-link-search=native={}", morloc_lib);
    println!("cargo:rustc-link-lib=dylib=morloc");
    println!("cargo:rustc-link-arg=-Wl,-rpath,{}", morloc_lib);
}
