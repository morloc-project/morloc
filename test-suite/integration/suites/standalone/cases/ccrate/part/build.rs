fn main() {
    let cpp = std::path::Path::new("part.cpp").exists();
    cc::Build::new().cpp(cpp).file(if cpp { "part.cpp" } else { "part.c" }).compile("part");
}
