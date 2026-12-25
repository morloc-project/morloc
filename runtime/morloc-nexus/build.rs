#[path = "../morloc-runtime-types/src/env.rs"]
#[allow(dead_code)]
mod env;

fn main() {
    println!("cargo:rerun-if-changed=build.rs");
    println!("cargo:rerun-if-env-changed={}", env::HOME.name);
    println!("cargo:rerun-if-env-changed=HOME");
    // SOLO-9
    if std::env::var_os("CARGO_FEATURE_STANDALONE").is_some() {
        return;
    }

    let morloc_lib = env::morloc_home().expect("no morloc home: set MORLOC_HOME or HOME").join("lib").display().to_string();
    println!("cargo:rustc-link-search=native={}", morloc_lib);
    println!("cargo:rustc-link-lib=dylib=morloc");

    // Embed loader-relative rpaths so the nexus finds libmorloc (.so/.dylib)
    // regardless of install location:
    //   <origin>/../lib               covers /opt/morloc/bin -> /opt/morloc/lib
    //   <origin>/../share/morloc/lib  covers ~/.local/bin -> ~/.local/share/morloc/lib
    // The loader's origin token is platform-specific: ELF expands $ORIGIN,
    // Mach-O (macOS) expands @loader_path.
    let origin = match std::env::var("CARGO_CFG_TARGET_OS").as_deref() {
        Ok("macos") => "@loader_path",
        _ => "$ORIGIN",
    };
    println!("cargo:rustc-link-arg=-Wl,-rpath,{}/../lib", origin);
    println!("cargo:rustc-link-arg=-Wl,-rpath,{}/../share/morloc/lib", origin);

    // Test and other dev binaries run out of target/debug/deps, where neither
    // loader-relative rpath resolves, so they cannot load libmorloc at all.
    // Add the absolute library directory for those builds; release binaries
    // keep only the relative rpaths and stay relocatable.
    if std::env::var("PROFILE").as_deref() == Ok("debug") {
        println!("cargo:rustc-link-arg=-Wl,-rpath,{}", morloc_lib);
    }
}
