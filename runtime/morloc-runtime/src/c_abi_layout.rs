//! Guard that `runtime/include/morloc.h` agrees with the Rust runtime.
//!
//! The header is compiled into a probe that prints, as the C compiler sees
//! them, the value of every constant it defines and the size, alignment and
//! field offsets of every type it declares (structs, unions and the
//! anonymous aggregates nested in them, enums, and scalar, pointer and
//! function-pointer typedefs). The header must declare the same things to
//! C and to C++, and the probe is built as both, since C++ reads its
//! `__cplusplus` branches. Each fact is compared
//! with its Rust twin, or the declaration is listed here with a reason, so
//! a constant or type added to the header fails until it is placed.

#[cfg(test)]
mod tests {
    use crate::manifest_ffi::*;
    use morloc_runtime_types::daemon_error;
    use morloc_runtime_types::packet::*;
    use morloc_runtime_types::schema::SerialType;
    use morloc_runtime_types::shm_types::*;
    use std::collections::{HashMap, HashSet};
    use std::mem::{align_of, offset_of, size_of};
    use std::path::{Path, PathBuf};
    use std::process::Command;

    fn header_dir() -> PathBuf {
        Path::new(env!("CARGO_MANIFEST_DIR")).join("../include")
    }

    #[derive(Debug, PartialEq)]
    struct Aggregate {
        name: String,
        union: bool,
        fields: Vec<String>,
    }

    #[derive(Debug, Default, PartialEq)]
    struct Header {
        /// Object-like macros and their bodies.
        defines: Vec<(String, String)>,
        enum_constants: Vec<String>,
        /// Each enum and its constants in order.
        enums: Vec<(String, Vec<String>)>,
        aggregates: Vec<Aggregate>,
        /// Typedefs of a scalar, a pointer or an enum, and enum tags.
        scalars: Vec<String>,
        /// Function-pointer typedefs.
        fn_types: Vec<String>,
        /// Typedefs of a struct the header never defines.
        incomplete: Vec<String>,
        /// Typedefs naming an aggregate that already has a name.
        aliases: Vec<String>,
    }

    /// The byte after the string or char literal that opens at `at`.
    fn literal_end(s: &[u8], at: usize) -> usize {
        let q = s[at];
        let mut i = at + 1;
        while i < s.len() && s[i] != q {
            i += if s[i] == b'\\' { 2 } else { 1 };
        }
        i + 1
    }

    /// The offset of the first code byte from `from` (outside literals and,
    /// unless `stop` says otherwise, outside nested braces) for which `stop`
    /// holds, given the brace depth there.
    fn find_code(s: &str, from: usize, mut stop: impl FnMut(u8, usize) -> bool) -> Option<usize> {
        let b = s.as_bytes();
        let mut depth = 0usize;
        let mut i = from;
        while i < b.len() {
            match b[i] {
                b'"' | b'\'' => {
                    i = literal_end(b, i);
                    continue;
                }
                b'{' => depth += 1,
                b'}' => depth = depth.saturating_sub(1),
                _ => {}
            }
            let d = if b[i] == b'}' { depth + 1 } else { depth };
            if stop(b[i], d) {
                return Some(i);
            }
            i += 1;
        }
        None
    }

    /// The `{ .. }` body that opens at byte `open`, and the byte after it.
    fn braced(src: &str, open: usize) -> (&str, usize) {
        assert_eq!(src.as_bytes()[open], b'{');
        let close = find_code(src, open, |c, d| c == b'}' && d == 1).unwrap_or_else(|| panic!("unterminated body in morloc.h at byte {open}"));
        (&src[open + 1..close], close + 1)
    }

    /// Split a body at the separator `sep` outside any nested braces or literals.
    fn top_level(body: &str, sep: u8) -> Vec<String> {
        let mut out = Vec::new();
        let mut from = 0;
        while let Some(at) = find_code(body, from, |c, d| c == sep && d == 0) {
            out.push(body[from..at].trim().to_string());
            from = at + 1;
        }
        out.push(body[from..].trim().to_string());
        out.retain(|d| !d.is_empty());
        out
    }

    fn semicolon(s: &str, from: usize) -> usize {
        find_code(s, from, |c, d| c == b';' && d == 0).expect("a declaration ends in `;`")
    }

    /// The name a field declaration declares, and the body of the anonymous
    /// aggregate it declares, if any.
    fn field_name(decl: &str) -> (String, Option<(bool, String)>) {
        if let Some(open) = find_code(decl, 0, |c, _| c == b'{') {
            let (body, end) = braced(decl, open);
            return (decl[end..].trim().to_string(), Some((decl[..open].contains("union"), body.to_string())));
        }
        let mut d = decl.trim();
        if let Some(b) = d.find('[') {
            if d.find('(').is_none_or(|p| b < p) {
                d = &d[..b];
            }
        }
        if let Some(star) = d.find("(*") {
            let rest = &d[star + 2..];
            return (rest[..rest.find(')').unwrap()].trim().to_string(), None);
        }
        let at = d.rfind(|c: char| c.is_whitespace() || c == '*').expect("a field has a type and a name");
        (d[at + 1..].trim().to_string(), None)
    }

    fn ident_at(s: &str, at: usize) -> &str {
        let end = s[at..].find(|c: char| !(c.is_ascii_alphanumeric() || c == '_')).map_or(s.len(), |e| at + e);
        &s[at..end]
    }

    fn skip_space(s: &str, at: usize) -> usize {
        at + s[at..].len() - s[at..].trim_start().len()
    }

    /// Skip `__attribute__((..))` at `at`.
    fn skip_attribute(s: &str, at: usize) -> usize {
        let at = skip_space(s, at);
        if !s[at..].starts_with("__attribute__") {
            return at;
        }
        let b = s.as_bytes();
        let mut depth = 0usize;
        let mut i = at;
        while i < b.len() {
            match b[i] {
                b'"' | b'\'' => {
                    i = literal_end(b, i);
                    continue;
                }
                b'(' => depth += 1,
                b')' => {
                    depth -= 1;
                    if depth == 0 {
                        return skip_space(s, i + 1);
                    }
                }
                _ => {}
            }
            i += 1;
        }
        panic!("unterminated attribute in morloc.h");
    }

    /// Record the aggregate `name` with `body`, and each anonymous aggregate
    /// nested in it at any depth as `name.field`, inner ones first.
    fn record(name: String, union: bool, body: &str, tag: String, out: &mut Vec<(String, Aggregate)>) {
        let mut fields = Vec::new();
        for decl in top_level(body, b';') {
            let (field, nested) = field_name(&decl);
            assert!(!field.is_empty(), "{name} has an unnamed member, which the probe cannot address");
            if let Some((u, inner)) = nested {
                record(format!("{name}.{field}"), u, &inner, String::new(), out);
            }
            fields.push(field);
        }
        out.push((tag, Aggregate { name, union, fields }));
    }

    /// Read the declarations of preprocessed header text: `#define` lines
    /// as `cc -dD` writes them, and C declarations.
    fn parse_header(text: &str) -> Header {
        let mut h = Header::default();
        let mut code = String::new();
        for line in text.lines() {
            if let Some(def) = line.strip_prefix("#define ") {
                let name = ident_at(def, 0);
                if !def[name.len()..].starts_with('(') {
                    h.defines.push((name.to_string(), def[name.len()..].trim().to_string()));
                }
            } else if !line.starts_with('#') {
                code.push_str(line);
                code.push('\n');
            }
        }
        let mut tags: Vec<(String, String)> = Vec::new();
        let mut transparent = 0usize;
        let mut defined: Vec<(String, Aggregate)> = Vec::new();
        let bytes = code.as_bytes();
        let mut depth = 0usize;
        let mut statement = 0usize;
        let mut i = 0usize;
        while i < code.len() {
            let c = bytes[i];
            let word_start = i == 0 || !(bytes[i - 1].is_ascii_alphanumeric() || bytes[i - 1] == b'_');
            match c {
                b'"' | b'\'' => {
                    i = literal_end(bytes, i);
                    continue;
                }
                b'{' if depth == 0 && code[statement..i].trim() == "extern \"C\"" => {
                    transparent += 1;
                    statement = i + 1;
                }
                b'}' if depth == 0 && transparent > 0 => {
                    transparent -= 1;
                    statement = i + 1;
                }
                b'{' => depth += 1,
                b'}' => depth -= 1,
                b';' if depth == 0 => statement = i + 1,
                _ if depth == 0 && word_start && (c.is_ascii_alphabetic() || c == b'_') => {
                    let word = ident_at(&code, i);
                    let typedef = code[statement..i].trim_end().ends_with("typedef");
                    if matches!(word, "struct" | "union" | "enum") {
                        let mut at = skip_attribute(&code, i + word.len());
                        let tag = ident_at(&code, at).to_string();
                        at = skip_attribute(&code, at + tag.len());
                        if code[at..].starts_with('{') {
                            let (body, end) = braced(&code, at);
                            let semi = semicolon(&code, end);
                            let declared = code[skip_attribute(&code, end)..semi].trim().to_string();
                            let name = if typedef { declared } else { format!("{word} {tag}") };
                            if word == "enum" {
                                let constants: Vec<String> =
                                    top_level(body, b',').iter().map(|c| c.split('=').next().unwrap().trim().to_string()).collect();
                                h.enum_constants.extend(constants.iter().cloned());
                                h.enums.push((name.clone(), constants));
                                h.scalars.push(name);
                            } else {
                                record(name, word == "union", body, tag, &mut defined);
                            }
                            statement = semi + 1;
                            i = semi + 1;
                            continue;
                        } else if typedef {
                            let semi = semicolon(&code, at);
                            tags.push((code[at..semi].trim().to_string(), tag));
                        }
                    } else if typedef && word != "typedef" {
                        let semi = semicolon(&code, i);
                        let decl = &code[i..semi];
                        let name = field_name(decl).0;
                        if decl.contains("(*") {
                            h.fn_types.push(name);
                        } else {
                            assert!(!decl.contains('('), "morloc.h typedef `{decl}` has a form this test does not read");
                            h.scalars.push(name);
                        }
                        statement = semi + 1;
                        i = semi + 1;
                        continue;
                    }
                    i += word.len();
                    continue;
                }
                _ => {}
            }
            i += 1;
        }
        for (alias, tag) in tags {
            match defined.iter_mut().find(|(t, _)| *t == tag) {
                Some((_, a)) if a.name == format!("struct {tag}") || a.name == format!("union {tag}") => a.name = alias,
                Some((_, a)) if a.name == alias => {}
                Some(_) => h.aliases.push(alias),
                None if !h.incomplete.contains(&alias) => h.incomplete.push(alias),
                None => {}
            }
        }
        h.aggregates = defined.into_iter().map(|(_, a)| a).collect();
        h
    }

    #[test]
    fn the_header_reader_finds_each_kind_of_declaration() {
        let text = "#define GUARD\n#define N ((uint64_t)7)\n#define F(x) x\n\
            typedef struct opaque_s opaque_t;\n\
            typedef struct alias_s alias_t;\n\
            typedef struct alias_s alias2_t;\n\
            extern \"C\" {\n\
            typedef ssize_t rel_t;\n\
            typedef void (*cb_t)(int);\n\
            typedef _Bool (*pred_t)(int);\n\
            typedef struct __attribute__((packed)) p_s { uint8_t a; uint8_t pad[7]; } p_t;\n\
            struct alias_s { int x; void (*release)(struct alias_s*); };\n\
            typedef struct { int k; union { int* a; struct { char c; double d; } in; } u; } anon_t;\n\
            typedef enum { E_A = 0, E_B } e_t;\n\
            int f(struct p_s* p);\n\
            static inline anon_t g(void) { anon_t s = { 0 }; const char* t = \"}; {\"; char q = '{'; return s; }\n\
            struct alone { char name[sizeof(((struct p_s*)0)->pad)]; };\n\
            typedef struct __attribute__((deprecated(\"a ) in a string\"))) q_s { int z; } q_t;\n\
            }\n";
        let h = parse_header(text);
        assert_eq!(h.defines, [("GUARD".to_string(), String::new()), ("N".to_string(), "((uint64_t)7)".to_string())]);
        assert_eq!(h.enum_constants, ["E_A", "E_B"]);
        assert_eq!(h.scalars, ["rel_t", "e_t"]);
        assert_eq!(h.fn_types, ["cb_t", "pred_t"]);
        assert_eq!(h.incomplete, ["opaque_t"]);
        assert_eq!(h.aliases, ["alias2_t"]);
        assert_eq!(h.enums, [("e_t".to_string(), vec!["E_A".to_string(), "E_B".to_string()])]);
        let names: Vec<(&str, bool, Vec<&str>)> =
            h.aggregates.iter().map(|a| (a.name.as_str(), a.union, a.fields.iter().map(String::as_str).collect())).collect();
        assert_eq!(
            names,
            [
                ("p_t", false, vec!["a", "pad"]),
                ("alias_t", false, vec!["x", "release"]),
                ("anon_t.u.in", false, vec!["c", "d"]),
                ("anon_t.u", true, vec!["a", "in"]),
                ("anon_t", false, vec!["k", "u"]),
                ("struct alone", false, vec!["name"]),
                ("q_t", false, vec!["z"]),
            ]
        );
    }

    /// Removes its directory when dropped.
    struct ProbeDir(PathBuf);

    impl Drop for ProbeDir {
        fn drop(&mut self) {
            let _ = std::fs::remove_dir_all(&self.0);
        }
    }

    /// The standard output of `cmd`, which must succeed.
    fn run(mut cmd: Command, what: &str) -> Vec<u8> {
        let shown = format!("{cmd:?}");
        let out = cmd.output().unwrap_or_else(|e| panic!("{what}: cannot run {shown}: {e}"));
        assert!(out.status.success(), "{what}: {shown} failed ({}):\n{}", out.status, String::from_utf8_lossy(&out.stderr));
        out.stdout
    }

    #[derive(Clone, Copy, Debug)]
    enum Lang {
        C,
        Cxx,
    }

    impl Lang {
        fn compiler(self) -> Command {
            let (var, default) = match self {
                Lang::C => ("CC", "cc"),
                Lang::Cxx => ("CXX", "c++"),
            };
            let line = std::env::var(var).unwrap_or_else(|_| default.to_string());
            let mut words = line.split_whitespace();
            let mut cmd = Command::new(words.next().unwrap_or_else(|| panic!("${var} is empty")));
            cmd.args(words);
            cmd
        }

        fn flags(self) -> [&'static str; 3] {
            match self {
                Lang::C => ["-std=gnu11", "-x", "c"],
                Lang::Cxx => ["-std=c++17", "-x", "c++"],
            }
        }
    }

    /// morloc.h as the compiler of `lang` reads it, with its macro definitions.
    fn preprocessed_header_as(lang: Lang) -> String {
        let mut cmd = lang.compiler();
        cmd.args(lang.flags()).args(["-E", "-dD"]).arg(header_dir().join("morloc.h"));
        let text = String::from_utf8(run(cmd, &format!("preprocessing morloc.h as {lang:?}"))).unwrap();
        let mut ours = String::new();
        let mut in_header = false;
        for line in text.lines() {
            if let Some(marker) = line.strip_prefix("# ") {
                if marker.starts_with(|c: char| c.is_ascii_digit()) {
                    in_header = marker.split('"').nth(1).is_some_and(|f| f.ends_with("morloc.h"));
                    continue;
                }
            }
            if in_header {
                ours.push_str(line);
                ours.push('\n');
            }
        }
        ours
    }

    /// The header's declarations, which C and C++ must both see.
    fn header() -> Header {
        let c = parse_header(&preprocessed_header_as(Lang::C));
        let mut cxx = parse_header(&preprocessed_header_as(Lang::Cxx));
        let names = |h: &Header| h.defines.iter().map(|(n, _)| n.clone()).collect::<Vec<_>>();
        assert_eq!(names(&c), names(&cxx), "morloc.h defines other macros for C than for C++");
        cxx.defines = c.defines.clone();
        assert_eq!(c, cxx, "morloc.h declares other things for C than for C++");
        c
    }

    fn is_numeric(body: &str) -> bool {
        !body.is_empty()
            && !body.starts_with('"')
            && body
                .split(|c: char| !(c.is_ascii_alphanumeric() || c == '_'))
                .filter(|w| !w.is_empty())
                .all(|w| w.starts_with(|c: char| c.is_ascii_digit()) || ["uint64_t", "size_t", "command_type_t"].contains(&w))
    }

    #[derive(Default)]
    struct Probe {
        values: HashMap<String, i128>,
        strings: HashMap<String, String>,
        /// (size, align) of each type, and of each field (offset, size).
        types: HashMap<String, (usize, usize)>,
        fields: HashMap<(String, String), (usize, usize)>,
    }

    /// The C type an aggregate's name stands for, and the path from it to
    /// the aggregate (empty, or `.field` for a nested one).
    fn c_type(name: &str) -> (&str, &str) {
        match name.find('.') {
            Some(dot) => (&name[..dot], &name[dot..]),
            None => (name, ""),
        }
    }

    /// Compile and run, in `lang`, a program that prints what the compiler
    /// makes of each declaration in `h`.
    fn probe(h: &Header, lang: Lang, tag: &str) -> Probe {
        let mut c = String::from(
            "#include <stdio.h>\n#include <stddef.h>\n#include \"morloc.h\"\n\
             #ifdef __cplusplus\n#define ALIGNOF(t) alignof(t)\n#else\n#define ALIGNOF(t) _Alignof(t)\n#endif\n\
             #define V(n) printf(\"V\\t%s\\t%d\\t%llu\\n\", #n, (n) < 0, (unsigned long long)(n));\n\
             int main(void) {\n",
        );
        for (name, body) in &h.defines {
            if is_numeric(body) {
                c.push_str(&format!("V({name})\n"));
            } else if body.starts_with('"') {
                c.push_str(&format!("printf(\"S\\t%s\\t%s\\n\", \"{name}\", {name});\n"));
            }
        }
        for name in &h.enum_constants {
            c.push_str(&format!("V({name})\n"));
        }
        for name in h.scalars.iter().chain(&h.fn_types) {
            c.push_str(&format!("printf(\"T\\t{name}\\t%zu\\t%zu\\n\", sizeof({name}), ALIGNOF({name}));\n"));
        }
        for a in &h.aggregates {
            let (ty, path) = c_type(&a.name);
            let place = format!("((({ty}*)0)->{})", path.trim_start_matches('.'));
            let (size, align) = if path.is_empty() {
                (format!("sizeof({ty})"), format!("ALIGNOF({ty})"))
            } else {
                (format!("sizeof{place}"), format!("__alignof__{place}"))
            };
            c.push_str(&format!("printf(\"T\\t{}\\t%zu\\t%zu\\n\", {size}, {align});\n", a.name));
            for f in &a.fields {
                let (base, off) = if path.is_empty() {
                    (String::from("0"), format!("offsetof({ty}, {f})"))
                } else {
                    let p = path.trim_start_matches('.');
                    (format!("offsetof({ty}, {p})"), format!("offsetof({ty}, {p}.{f})"))
                };
                let member = if path.is_empty() { format!("(({ty}*)0)->{f}") } else { format!("(({ty}*)0)->{}.{f}", &path[1..]) };
                c.push_str(&format!(
                    "printf(\"F\\t{}\\t{f}\\t%zu\\t%zu\\n\", (size_t)({off} - {base}), sizeof({member}));\n",
                    a.name
                ));
            }
        }
        c.push_str("return 0;\n}\n");
        let dir = ProbeDir(Path::new(env!("OUT_DIR")).join(format!("header_probe_{}_{tag}_{lang:?}", std::process::id())));
        std::fs::create_dir_all(&dir.0).unwrap_or_else(|e| panic!("cannot create {}: {e}", dir.0.display()));
        let src = dir.0.join("probe.src");
        let exe = dir.0.join("probe");
        std::fs::write(&src, &c).unwrap_or_else(|e| panic!("cannot write {}: {e}", src.display()));
        let mut build = lang.compiler();
        build.args(lang.flags()).arg("-w").arg("-I").arg(header_dir()).arg(&src).arg("-o").arg(&exe);
        run(build, &format!("compiling the morloc.h probe as {lang:?}"));
        let out = run(Command::new(&exe), &format!("running the morloc.h probe built as {lang:?}"));
        let mut p = Probe::default();
        for line in String::from_utf8(out).unwrap().lines() {
            let f: Vec<&str> = line.split('\t').collect();
            match f[0] {
                "V" => {
                    let u: u64 = f[3].parse().unwrap();
                    let v = if f[2] == "1" { u as i64 as i128 } else { u as i128 };
                    p.values.insert(f[1].to_string(), v);
                }
                "S" => {
                    p.strings.insert(f[1].to_string(), f[2].to_string());
                }
                "T" => {
                    p.types.insert(f[1].to_string(), (f[2].parse().unwrap(), f[3].parse().unwrap()));
                }
                "F" => {
                    p.fields.insert((f[1].to_string(), f[2].to_string()), (f[3].parse().unwrap(), f[4].parse().unwrap()));
                }
                _ => panic!("unexpected probe line {line}"),
            }
        }
        p
    }

    /// Header constants and the Rust values they must equal.
    macro_rules! values {
        ($($c:ident = $r:expr),* $(,)?) => { vec![$((stringify!($c), ($r) as i128)),*] };
    }

    fn rust_values() -> Vec<(&'static str, i128)> {
        use crate::arrow_shm::*;
        use morloc_runtime_types as t;
        values![
            MORLOC_ABI_VERSION = t::MORLOC_ABI_VERSION,
            MAX_FILENAME_SIZE = MAX_FILENAME_SIZE,
            MAX_PATH_SIZE = MAX_PATH_SIZE,
            VOLNULL = VOLNULL,
            RELNULL = RELNULL,
            SHM_MAGIC = SHM_MAGIC,
            BLK_MAGIC = BLK_MAGIC,
            MAX_VOLUME_NUMBER = MAX_VOLUME_NUMBER,
            MORLOC_PRIMARY_VOLUME = PRIMARY_VOLUME,
            RELPTR_VOL_IDX_SHIFT = VOL_IDX_SHIFT,
            RELPTR_VOL_IDX_MASK = VOL_IDX_MASK,
            RELPTR_OFFSET_MASK = OFFSET_MASK,
            RELPTR_SENTINEL_MASK = SENTINEL_MASK,
            MORLOC_PACKET_MAGIC = PACKET_MAGIC,
            PACKET_TYPE_DATA = PACKET_TYPE_DATA,
            PACKET_TYPE_CALL = PACKET_TYPE_CALL,
            PACKET_TYPE_PING = PACKET_TYPE_PING,
            PACKET_TYPE_STREAM = PACKET_TYPE_STREAM,
            PACKET_TYPE_FOOTER = PACKET_TYPE_FOOTER,
            STREAM_LENGTH_SENTINEL = STREAM_LENGTH_SENTINEL,
            STREAM_TAIL_SIZE = STREAM_TAIL_SIZE,
            PACKET_ENTRYPOINT_LOCAL = PACKET_ENTRYPOINT_LOCAL,
            PACKET_ENTRYPOINT_REMOTE_SFS = PACKET_ENTRYPOINT_REMOTE_SFS,
            PACKET_SOURCE_MESG = PACKET_SOURCE_MESG,
            PACKET_SOURCE_FILE = PACKET_SOURCE_FILE,
            PACKET_SOURCE_RPTR = PACKET_SOURCE_RPTR,
            PACKET_FORMAT_JSON = PACKET_FORMAT_JSON,
            PACKET_FORMAT_TEXT = PACKET_FORMAT_TEXT,
            PACKET_FORMAT_DATA = PACKET_FORMAT_DATA,
            PACKET_FORMAT_VOIDSTAR = PACKET_FORMAT_VOIDSTAR,
            PACKET_FORMAT_ARROW = PACKET_FORMAT_ARROW,
            PACKET_COMPRESSION_NONE = PACKET_COMPRESSION_NONE,
            PACKET_COMPRESSION_ZSTD = PACKET_COMPRESSION_ZSTD,
            PACKET_ENCRYPTION_NONE = PACKET_ENCRYPTION_NONE,
            PACKET_STATUS_PASS = PACKET_STATUS_PASS,
            PACKET_STATUS_FAIL = PACKET_STATUS_FAIL,
            PACKET_STATUS_PIPE_CLOSED = PACKET_STATUS_PIPE_CLOSED,
            PACKET_STATUS_PEER_DIED = PACKET_STATUS_PEER_DIED,
            PACKET_STATUS_CONVERSION_FAILED = PACKET_STATUS_CONVERSION_FAILED,
            MLC_RESULT_PIPE_CLOSED = t::MLC_RESULT_PIPE_CLOSED,
            MORLOC_INLINE_THRESHOLD = MORLOC_INLINE_THRESHOLD,
            MORLOC_METADATA_TYPE_SCHEMA_STRING = METADATA_TYPE_SCHEMA_STRING,
            MORLOC_METADATA_TYPE_XXHASH = METADATA_TYPE_XXHASH,
            MORLOC_METADATA_TYPE_VOL_INDEX = METADATA_TYPE_VOL_INDEX,
            MORLOC_METADATA_TYPE_FRAME_INDEX = METADATA_TYPE_FRAME_INDEX,
            MORLOC_METADATA_TYPE_SUBPACKET_INDEX = METADATA_TYPE_SUBPACKET_INDEX,
            MORLOC_METADATA_TYPE_STREAM_DIAG = METADATA_TYPE_STREAM_DIAG,
            MORLOC_METADATA_TYPE_FOOTER_FINAL = METADATA_TYPE_FOOTER_FINAL,
            MORLOC_METADATA_TYPE_FOOTER_STATUS = METADATA_TYPE_FOOTER_STATUS,
            MORLOC_METADATA_TYPE_PROGRAM_FILE = METADATA_TYPE_PROGRAM_FILE,
            MORLOC_METADATA_TYPE_UNMARKED = METADATA_TYPE_UNMARKED,
            MLC_KIND_IFILE = MLC_KIND_IFILE,
            MLC_KIND_ISTREAM = MLC_KIND_ISTREAM,
            MLC_KIND_OSTREAM = MLC_KIND_OSTREAM,
            MLC_KIND_CHANNEL = MLC_KIND_CHANNEL,
            MORLOC_STREAM_DIAG_VERSION = STREAM_DIAG_VERSION,
            MORLOC_STREAM_DIAG_TAIL_MAX = STREAM_DIAG_TAIL_MAX,
            MORLOC_STREAM_TEMP_FOOTER_BYTES = STREAM_TEMP_FOOTER_BYTES,
            MORLOC_VARIANT_PAYLOAD_OFFSET = t::slots::VARIANT_PAYLOAD_OFFSET,
            MORLOC_PANIC_EXIT_STATUS = t::panic::PANIC_EXIT_STATUS,
            DAEMON_ERROR_OK = daemon_error::OK,
            DAEMON_ERROR_BAD_REQUEST = daemon_error::BAD_REQUEST,
            DAEMON_ERROR_NOT_FOUND = daemon_error::NOT_FOUND,
            DAEMON_ERROR_TIMEOUT = daemon_error::TIMEOUT,
            DAEMON_ERROR_RECOVERING = daemon_error::RECOVERING,
            DAEMON_ERROR_INTERNAL = daemon_error::INTERNAL,
            DAEMON_ERROR_FAILED = daemon_error::FAILED,
            DAEMON_ERROR_FORBIDDEN = daemon_error::FORBIDDEN,
            DAEMON_ERROR_LIMIT = daemon_error::LIMIT,
            DAEMON_ERROR_REPLY_LIMIT = daemon_error::REPLY_LIMIT,
            ARROW_SHM_MAGIC = ARROW_SHM_MAGIC,
            ARROW_SHM_VERSION = ARROW_SHM_VERSION,
            ARROW_BUFFER_ALIGN = ARROW_BUFFER_ALIGN,
            ARROW_FLAG_DICTIONARY_ORDERED = ARROW_FLAG_DICTIONARY_ORDERED,
            ARROW_FLAG_NULLABLE = ARROW_FLAG_NULLABLE,
            ARROW_FLAG_MAP_KEYS_SORTED = ARROW_FLAG_MAP_KEYS_SORTED,
            ARROW_BUF_NULL = BUF_NULL,
            ARROW_BUF_LOCAL = BUF_LOCAL,
            ARROW_BUF_EXTERN = BUF_EXTERN,
            MLC_WRITE_FALLBACK = t::MLC_WRITE_FALLBACK,
            MLC_WRITE_NOWAIT = t::MLC_WRITE_NOWAIT,
            MLC_WRITE_WOULD_BLOCK = t::MLC_WRITE_WOULD_BLOCK,
            MLC_PLACE_VALID_TEXT = t::MLC_PLACE_VALID_TEXT,
            MLC_WRITE_NOT_TEXT = t::MLC_WRITE_NOT_TEXT,
            MLC_WRITE_NOT_SYMBOL = t::MLC_WRITE_NOT_SYMBOL,
        ]
    }

    /// A Rust enum and the header constant for each variant. The match is
    /// exhaustive, so a variant added in Rust fails to compile until it is
    /// listed here.
    macro_rules! enum_twin {
        ($rust:ident, $c:literal, [ $( $v:ident => $name:ident ),* $(,)? ]) => {{
            let _ = |x: $rust| match x { $( $rust::$v => () ),* };
            ($c, vec![$( (stringify!($name), $rust::$v as i128) ),*])
        }};
    }

    /// Each mirrored enum: its header name and its (constant, value) list.
    fn enum_twins() -> Vec<(&'static str, Vec<(&'static str, i128)>)> {
        use crate::http_ffi::DaemonMethod;
        let prefix = concat!("MORLOC", "_");
        let serial: Vec<(&'static str, i128)> = SerialType::ALL
            .iter()
            .map(|k| (&*format!("{prefix}{k:?}").to_uppercase().leak(), *k as i128))
            .collect();
        vec![
            ("morloc_serial_type", serial),
            enum_twin!(MorlocExpressionType, "morloc_expression_type", [
                Dat => MORLOC_X_DAT,
                App => MORLOC_X_APP,
                Lam => MORLOC_X_LAM,
                Bnd => MORLOC_X_BND,
                Pat => MORLOC_X_PAT,
                Fmt => MORLOC_X_FMT,
                Show => MORLOC_X_SHOW,
                Read => MORLOC_X_READ,
                Hash => MORLOC_X_HASH,
                Save => MORLOC_X_SAVE,
                Load => MORLOC_X_LOAD,
                Map => MORLOC_X_MAP,
                Open => MORLOC_X_OPEN,
                Close => MORLOC_X_CLOSE,
                FSchema => MORLOC_X_FSCHEMA,
                FLength => MORLOC_X_FLENGTH,
                IFileWalk => MORLOC_X_IFILE_WALK,
                Next => MORLOC_X_NEXT,
                Stream => MORLOC_X_STREAM,
                OpenOStream => MORLOC_X_OPEN_OSTREAM,
                Write => MORLOC_X_WRITE,
                Append => MORLOC_X_APPEND,
                Concat => MORLOC_X_CONCAT,
                Flush => MORLOC_X_FLUSH,
                Stdin => MORLOC_X_STDIN,
                Stdout => MORLOC_X_STDOUT,
                Stderr => MORLOC_X_STDERR,
                Throw => MORLOC_X_THROW,
                Try => MORLOC_X_TRY,
                If => MORLOC_X_IF,
                StreamLayout => MORLOC_X_STREAM_LAYOUT,
                TagTest => MORLOC_X_TAG_TEST,
                CtorField => MORLOC_X_CTOR_FIELD,
                CtorMake => MORLOC_X_CTOR_MAKE,
                ListLenTest => MORLOC_X_LIST_LEN_TEST,
                Equal => MORLOC_X_EQUAL,
                LessEq => MORLOC_X_LESS_EQ,
                Cond => MORLOC_X_COND,
                Chain => MORLOC_X_CHAIN,
                Lets => MORLOC_X_LETS,
                Widen => MORLOC_X_WIDEN,
                Narrow => MORLOC_X_NARROW,
            ]),
            enum_twin!(MorlocAppExpressionType, "morloc_app_expression_type", [
                Pattern => APPLY_PATTERN,
                Lambda => APPLY_LAMBDA,
                Format => APPLY_FORMAT,
            ]),
            enum_twin!(MorlocPatternType, "morloc_pattern_type", [
                ByKey => SELECT_BY_KEY,
                ByIndex => SELECT_BY_INDEX,
                End => SELECT_END,
                BracketIndex => SELECT_BRACKET_INDEX,
                BracketSlice => SELECT_BRACKET_SLICE,
            ]),
            enum_twin!(ManifestArgKind, "manifest_arg_kind_t", [
                Pos => MARG_POS,
                Opt => MARG_OPT,
                Flag => MARG_FLAG,
                Grp => MARG_GRP,
            ]),
            enum_twin!(DaemonMethod, "daemon_method_t", [
                Call => DAEMON_CALL,
                Discover => DAEMON_DISCOVER,
                Health => DAEMON_HEALTH,
                Eval => DAEMON_EVAL,
                Typecheck => DAEMON_TYPECHECK,
                Bind => DAEMON_BIND,
                Bindings => DAEMON_BINDINGS,
                Unbind => DAEMON_UNBIND,
            ]),
        ]
    }

    /// Header macros with no Rust twin, and why.
    const C_ONLY: &[(&str, &str)] = &[
        (stringify!(__MORLOC_H__), "include guard"),
        (stringify!(ARROW_C_DATA_INTERFACE), "include guard"),
        (stringify!(MORLOC_ATOMIC_SIZE), "type"),
        (stringify!(ERRMSG), "parameter syntax"),
        (stringify!(MAX_ERRMSG_SIZE), "C++ pool buffer"),
    ];

    fn constant_problems(h: &Header, p: &Probe) -> Vec<String> {
        let mut rust: HashMap<String, i128> = rust_values().into_iter().map(|(n, v)| (n.to_string(), v)).collect();
        let mut problems = Vec::new();
        for (c_enum, constants) in enum_twins() {
            let want: HashSet<&str> = constants.iter().map(|(n, _)| *n).collect();
            match h.enums.iter().find(|(n, _)| n == c_enum) {
                Some((_, got)) if got.iter().map(String::as_str).collect::<HashSet<_>>() == want => {}
                got => problems.push(format!("{c_enum}: constants are {:?} in morloc.h but {want:?} in Rust", got.map(|g| &g.1))),
            }
            rust.extend(constants.into_iter().map(|(n, v)| (n.to_string(), v)));
        }
        let strings: HashMap<String, String> =
            [(stringify!(MORLOC_METADATA_HEADER_MAGIC).to_string(), String::from_utf8(METADATA_HEADER_MAGIC.to_vec()).unwrap())].into();
        let c_only: HashSet<&str> = C_ONLY.iter().map(|(n, _)| *n).collect();
        let mut seen = HashSet::new();
        let names = h.defines.iter().map(|(n, _)| n).chain(&h.enum_constants);
        for name in names {
            seen.insert(name.clone());
            if let Some(want) = rust.get(name) {
                match p.values.get(name) {
                    Some(got) if got == want => {}
                    got => problems.push(format!("{name} is {got:?} in morloc.h but {want} in Rust")),
                }
            } else if let Some(want) = strings.get(name) {
                if p.strings.get(name) != Some(want) {
                    problems.push(format!("{name} is {:?} in morloc.h but {want:?} in Rust", p.strings.get(name)));
                }
            } else if !c_only.contains(name.as_str()) {
                problems.push(format!("{name} is in morloc.h but neither compared with a Rust value nor listed in C_ONLY"));
            }
        }
        for name in rust.keys().chain(strings.keys()).map(String::as_str).chain(c_only.iter().copied()) {
            if !seen.contains(name) {
                problems.push(format!("{name} is listed here but morloc.h does not define it"));
            }
        }
        problems
    }

    #[test]
    fn every_header_constant_matches_its_rust_value() {
        let h = header();
        let mut problems: Vec<String> = [Lang::C, Lang::Cxx]
            .into_iter()
            .flat_map(|lang| constant_problems(&h, &probe(&h, lang, "values")).into_iter().map(move |e| format!("{lang:?}: {e}")))
            .collect();
        problems.sort();
        assert!(problems.is_empty(), "morloc.h constants disagree with the Rust runtime:\n{}", problems.join("\n"));
    }

    /// The byte size of one field of a `#[repr(C)]` type, without
    /// constructing or reading it. `addr_of!` on an uninitialized place
    /// computes an address only; nothing is dereferenced.
    macro_rules! rust_field_size {
        ($t:ty, $f:tt) => {{
            fn size_of_pointee<T>(_: *const T) -> usize {
                size_of::<T>()
            }
            let uninit = std::mem::MaybeUninit::<$t>::uninit();
            let base = uninit.as_ptr();
            size_of_pointee(unsafe { std::ptr::addr_of!((*base).$f) })
        }};
    }

    struct Twin {
        c: &'static str,
        /// The Rust union's name, for a union twin.
        union: Option<&'static str>,
        /// The Rust field names, in the order listed.
        rust_fields: Vec<&'static str>,
        size: usize,
        align: usize,
        /// (C name, offset, size) in declaration order.
        fields: Vec<(&'static str, usize, usize)>,
    }

    /// A header type and its Rust twin, field by field: `rust_field =>
    /// "c_field"`, the names differing only where C reserves the Rust one.
    macro_rules! twin {
        (union $rust:ident, $c:literal, [ $( $field:tt => $cname:literal ),* $(,)? ]) => {
            Twin {
                c: $c,
                union: Some(stringify!($rust)),
                rust_fields: vec![$( stringify!($field) ),*],
                size: size_of::<$rust>(),
                align: align_of::<$rust>(),
                fields: vec![$( ($cname, offset_of!($rust, $field), rust_field_size!($rust, $field)) ),*],
            }
        };
        ($rust:path, $c:literal, [ $( $field:tt => $cname:literal ),* $(,)? ]) => {{
            let _ = |x: &$rust| {
                let $rust { $( $field: _ ),* } = x;
            };
            Twin {
                c: $c,
                union: None,
                rust_fields: vec![$( stringify!($field) ),*],
                size: size_of::<$rust>(),
                align: align_of::<$rust>(),
                fields: vec![$( ($cname, offset_of!($rust, $field), rust_field_size!($rust, $field)) ),*],
            }
        }};
    }

    fn twins() -> Vec<Twin> {
        use crate::arrow_shm::{ArrowBufferDesc, ArrowNodeDesc, ArrowShmHeader};
        use crate::cschema::CSchema;
        vec![
            twin!(CSchema, "Schema", [
                serial_type => "type", size => "size", width => "width", offsets => "offsets", hint => "hint",
                parameters => "parameters", keys => "keys", name => "name", alignment => "alignment",
                data_alignment => "data_alignment", fixed_width => "fixed_width", converted => "converted",
            ]),
            twin!(Array, "Array", [size => "size", data => "data"]),
            twin!(CommandType, "packet_command_type_t", [cmd_type => "type", padding => "padding"]),
            twin!(CommandCall, "packet_command_call_t", [
                cmd_type => "type", entrypoint => "entrypoint", padding => "padding", midx => "midx",
            ]),
            twin!(CommandData, "packet_command_data_t", [
                cmd_type => "type", source => "source", format => "format", compression => "compression",
                encryption => "encryption", status => "status", generation => "generation",
            ]),
            twin!(CommandPing, "packet_command_ping_t", [cmd_type => "type", padding => "padding"]),
            twin!(union PacketCommand, "packet_command_t", [cmd_type => "cmd_type", call => "call", data => "data", ping => "ping"]),
            twin!(PacketHeader, "morloc_packet_header_t", [
                magic => "magic", plain => "plain", version => "version", flavor => "flavor", mode => "mode",
                command => "command", offset => "offset", length => "length",
            ]),
            twin!(MetadataHeader, "morloc_metadata_header_t", [magic => "magic", metadata_type => "type", size => "size"]),
            twin!(StreamDiag, "morloc_stream_diag_t", [
                diag_version => "diag_version", writer_pid => "writer_pid",
                n_oversize_subpackets => "n_oversize_subpackets", tail_len => "tail_len", _reserved => "_reserved",
                writer_start_time => "writer_start_time", subpacket_count => "subpacket_count",
                element_count => "element_count", bytes_uncompressed_total => "bytes_uncompressed_total",
                bytes_compressed_total => "bytes_compressed_total",
                largest_packet_uncompressed => "largest_packet_uncompressed",
                largest_packet_idx => "largest_packet_idx", first_flush_time => "first_flush_time",
                last_flush_time => "last_flush_time", tail => "tail",
            ]),
            twin!(crate::cli::ArgumentT, "argument_t", [
                value => "value", fields => "fields", default_fields => "default_fields", size => "size",
            ]),
            twin!(MorlocString, "morloc_string_t", [data => "data", size => "size"]),
            twin!(union Primitive, "primitive_t", [
                s => "s", str => "str", z => "z", b => "b", i1 => "i1", i2 => "i2", i4 => "i4", i8_ => "i8",
                u1 => "u1", u2 => "u2", u4 => "u4", u8_ => "u8", f4 => "f4", f8 => "f8",
            ]),
            twin!(MorlocDataArray, "morloc_data_array_t", [schema => "schema", size => "size", values => "values"]),
            twin!(union DataUnion, "morloc_data_t.data", [
                lit_val => "lit_val", tuple_val => "tuple_val", array_val => "array_val", voidstar => "voidstar",
            ]),
            twin!(MorlocData, "morloc_data_t", [is_voidstar => "is_voidstar", data => "data"]),
            twin!(union AppFunction, "morloc_app_expression_t.function", [pattern => "pattern", lambda => "lambda", fmt => "fmt"]),
            twin!(MorlocAppExpression, "morloc_app_expression_t", [
                atype => "type", function => "function", args => "args", nargs => "nargs",
            ]),
            twin!(MorlocLamExpression, "morloc_lam_expression_t", [nargs => "nargs", args => "args", body => "body"]),
            twin!(union PatternFields, "morloc_pattern_t.fields", [indices => "indices", keys => "keys"]),
            twin!(MorlocPattern, "morloc_pattern_t", [
                ptype => "type", size => "size", fields => "fields", selectors => "selectors",
            ]),
            twin!(MorlocSaveExpression, "morloc_save_expression_t", [
                format => "format", level => "level", value => "value", path => "path",
            ]),
            twin!(MorlocMapExpression, "morloc_map_expression_t", [func => "func", list => "list"]),
            twin!(MorlocTagTestExpression, "morloc_tag_test_expression_t", [subject => "subject", tag => "tag"]),
            twin!(MorlocCtorFieldExpression, "morloc_ctor_field_expression_t", [
                subject => "subject", tag => "tag", index => "index",
            ]),
            twin!(MorlocListLenTestExpression, "morloc_list_len_test_expression_t", [
                subject => "subject", length => "length",
            ]),
            twin!(MorlocCtorMakeExpression, "morloc_ctor_make_expression_t", [
                fields => "fields", nfields => "nfields", tag => "tag",
            ]),
            twin!(MorlocIfExpression, "morloc_if_expression_t", [
                cond => "cond", then_branch => "then_branch", else_branch => "else_branch",
            ]),
            twin!(MorlocOpenExpression, "morloc_open_expression_t", [kind => "kind", path => "path"]),
            twin!(MorlocIFileWalkExpression, "morloc_ifile_walk_expression_t", [
                handle => "handle", path => "path", args => "args", n_args => "n_args",
            ]),
            twin!(MorlocBinds, "morloc_binds_t", [names => "names", values => "values", n => "n"]),
            twin!(MorlocCondExpression, "morloc_cond_expression_t", [
                binds => "binds", conds => "conds", thens => "thens", n => "n", else_branch => "else_branch",
            ]),
            twin!(MorlocChainExpression, "morloc_chain_expression_t", [
                binds => "binds", args => "args", n => "n", is_and => "is_and",
            ]),
            twin!(MorlocLetsExpression, "morloc_lets_expression_t", [binds => "binds", body => "body"]),
            twin!(union ExprUnion, "morloc_expression_t.expr", [
                app_expr => "app_expr", lam_expr => "lam_expr", bnd_expr => "bnd_expr",
                interpolation => "interpolation", pattern_expr => "pattern_expr", data_expr => "data_expr",
                unary_expr => "unary_expr", save_expr => "save_expr", map_expr => "map_expr",
                tag_test_expr => "tag_test_expr", ctor_field_expr => "ctor_field_expr",
                ctor_make_expr => "ctor_make_expr", list_len_test_expr => "list_len_test_expr", if_expr => "if_expr",
                open_expr => "open_expr", ifile_walk_expr => "ifile_walk_expr", cond_expr => "cond_expr",
                chain_expr => "chain_expr", lets_expr => "lets_expr",
            ]),
            twin!(MorlocExpression, "morloc_expression_t", [etype => "type", schema => "schema", expr => "expr"]),
            twin!(ManifestPool, "manifest_pool_t", [
                lang => "lang", exec => "exec", socket => "socket", metadata_json => "metadata_json",
                allow_string_null => "allow_string_null",
            ]),
            twin!(ManifestBuild, "manifest_build_t", [path => "path", time => "time", morloc_version => "morloc_version"]),
            twin!(ManifestConstraint, "manifest_constraint_t", [ctype => "ctype", value_json => "value_json"]),
            twin!(ManifestGrpEntry, "manifest_grp_entry_t", [key => "key", arg => "arg"]),
            twin!(ManifestArg, "manifest_arg_t", [
                kind => "kind", schema => "schema", type_desc => "type_desc", metavar => "metavar",
                quoted => "quoted", short_opt => "short_opt", long_opt => "long_opt", long_rev => "long_rev",
                short_rev => "short_rev", default_val => "default_val", desc => "desc", n_desc => "n_desc",
                constraints => "constraints", n_constraints => "n_constraints", grp_short => "grp_short",
                grp_long => "grp_long", entries => "entries", n_entries => "n_entries",
                metadata_json => "metadata_json",
            ]),
            twin!(ManifestReturn, "manifest_return_t", [
                schema => "schema", type_desc => "type_desc", desc => "desc", n_desc => "n_desc",
                constraints => "constraints", n_constraints => "n_constraints", metadata_json => "metadata_json",
                mime => "mime", writer_schema => "writer_schema",
            ]),
            twin!(ManifestCmdGroup, "manifest_cmd_group_t", [
                name => "name", desc => "desc", n_desc => "n_desc", metadata_json => "metadata_json",
            ]),
            twin!(ManifestTerminal, "manifest_terminal_t", [
                short => "short_flag", long => "long_flag", entry => "entry", description => "description",
                render => "render", default => "is_default", kind => "kind",
            ]),
            twin!(ManifestCommand, "manifest_command_t", [
                name => "name", is_pure => "is_pure", mid => "mid", pool_index => "pool_index",
                needed_pools => "needed_pools", n_needed_pools => "n_needed_pools", desc => "desc",
                n_desc => "n_desc", args => "args", n_args => "n_args", ret => "ret", constraints => "constraints",
                n_constraints => "n_constraints", expr => "expr", group => "group", metadata_json => "metadata_json",
                terminals => "terminals", n_terminals => "n_terminals", internal => "internal", streams => "streams",
            ]),
            twin!(ManifestService, "manifest_service_t", [
                stype => "stype", host => "host", port => "port", socket => "socket", metadata_json => "metadata_json",
            ]),
            twin!(Manifest, "manifest_t", [
                name => "name", build => "build", pools => "pools", n_pools => "n_pools", commands => "commands",
                n_commands => "n_commands", groups => "groups", n_groups => "n_groups", service => "service",
                metadata_json => "metadata_json", unsafe_skip_null_check => "unsafe_skip_null_check", rust => "rust",
            ]),
            twin!(crate::packet_ffi::MorlocCall, "morloc_call_t", [
                midx => "midx", args => "args", nargs => "nargs", owns_args => "owns_args",
            ]),
            twin!(crate::ipc_ffi::LanguageDaemon, "language_daemon_t", [
                socket_path => "socket_path", tmpdir => "tmpdir", shm_basename => "shm_basename", shm => "shm",
                shm_default_size => "shm_default_size", server_fd => "server_fd", socket_dev => "socket_dev",
                socket_ino => "socket_ino", socket_hold => "socket_hold",
            ]),
            twin!(morloc_runtime_types::daemon_socket::MorlocSocket, "morloc_socket_t", [
                lang => "lang", syscmd => "syscmd", socket_filename => "socket_filename", pid => "pid",
            ]),
            twin!(crate::daemon_ffi::DaemonConfig, "daemon_config_t", [
                unix_socket_path => "unix_socket_path", tcp_port => "tcp_port", http_port => "http_port",
                port_file_path => "port_file_path", pool_check_fn => "pool_check_fn", pool_alive_fn => "pool_alive_fn",
                n_pools => "n_pools", eval_timeout => "eval_timeout", output_packet => "output_packet",
                compression_level => "compression_level", stop_pools_fn => "stop_pools_fn",
                emergency_exit_fn => "emergency_exit_fn",
            ]),
            twin!(crate::http_ffi::DaemonRequest, "daemon_request_t", [
                id => "id", method => "method", command => "command", args_json => "args_json", expr => "expr",
                name => "name", render => "render", media => "media", render_default => "render_default",
            ]),
            twin!(crate::daemon_ffi::DaemonResponse, "daemon_response_t", [
                id => "id", success => "success", error_kind => "error_kind", result_json => "result_json",
                error => "error", result_bytes => "result_bytes", result_len => "result_len", mime => "mime",
                action => "action", result_text => "result_text",
            ]),
            twin!(crate::router_ffi::RouterProgram, "router_program_t", [
                name => "name", manifest_path => "manifest_path", manifest => "manifest", daemon_pid => "daemon_pid",
                daemon_socket => "daemon_socket", state => "state",
            ]),
            twin!(crate::router_ffi::Router, "router_t", [
                programs => "programs", n_programs => "n_programs", fdb_path => "fdb_path",
            ]),
            twin!(crate::pool_ffi::PoolConfig, "pool_config_t", [
                local_dispatch => "local_dispatch", remote_dispatch => "remote_dispatch",
                dispatch_ctx => "dispatch_ctx", release_dispatch => "release_dispatch",
            ]),
            twin!(ArrowShmHeader, "arrow_shm_header_t", [
                magic => "magic", version => "version", n_columns => "n_columns", n_nodes => "n_nodes",
                n_rows => "n_rows", total_size => "total_size", metadata_offset => "metadata_offset",
                metadata_length => "metadata_length", n_buffers => "n_buffers", nodes_offset => "nodes_offset",
                buffers_offset => "buffers_offset", strtab_offset => "strtab_offset", strtab_length => "strtab_length",
            ]),
            twin!(ArrowNodeDesc, "arrow_node_desc_t", [
                length => "length", null_count => "null_count", offset => "offset", flags => "flags",
                format_offset => "format_offset", name_offset => "name_offset", metadata_offset => "metadata_offset",
                buffer_index => "buffer_index", n_buffers => "n_buffers", child_index => "child_index",
                n_children => "n_children", dictionary_index => "dictionary_index",
            ]),
            twin!(ArrowBufferDesc, "arrow_buffer_desc_t", [
                size => "size", offset => "offset", extern_ref => "extern_ref", kind => "kind", _pad => "pad",
            ]),
            twin!(crate::slurm_ffi::Resources, "resources_t", [memory => "memory", time => "time", cpus => "cpus", gpus => "gpus"]),
            twin!(MorlocVolEntry, "struct morloc_vol_entry", [data_base => "data_base", data_size => "data_size"]),
            twin!(crate::voidstar::MorlocSpace, "morloc_space_t", [base => "base", len => "len"]),
            twin!(crate::fork_pool::ForkPoolConfig, "morloc_fork_pool_t", [
                lang => "lang", ctx => "ctx", fork => "fork", worker_init => "worker_init", serve => "serve",
                before_retire => "before_retire", worker_exit => "worker_exit",
            ]),
            twin!(crate::intrinsics::IFileWalkArg, "mlc_ifile_walk_arg", [has => "has", _pad => "_pad", value => "value"]),
            // SLOT-36
            twin!(crate::stream::MlcRoom, "mlc_room_t", [
                slot => "slot", data => "data", end => "end", base => "base", origin => "origin",
            ]),
            twin!(crate::intrinsics::MlcPiece, "mlc_piece_t", [data => "data", n => "n"]),
        ]
    }

    /// Function-pointer typedefs. Each is compared as a pointer here; its
    /// signature is checked by c_abi_prototypes through the declarations
    /// and fields that carry it.
    const FN_TYPES: &[&str] = &[
        "pool_check_fn_t",
        "pool_alive_fn_t",
        "pool_dispatch_fn_t",
        "morloc_par_span_fn",
        "morloc_par_end_fn",
        "mlc_next_decode_fn",
        "mlc_slice_begin_fn",
    ];

    /// Scalar, pointer and enum typedefs, as (name, Rust size, Rust alignment).
    fn scalar_twins() -> Vec<(&'static str, usize, usize)> {
        vec![
            ("errmsg_", size_of::<*mut *mut u8>(), align_of::<*mut *mut u8>()),
            ("relptr_t", size_of::<RelPtr>(), align_of::<RelPtr>()),
            ("volptr_t", size_of::<VolPtr>(), align_of::<VolPtr>()),
            ("absptr_t", size_of::<AbsPtr>(), align_of::<AbsPtr>()),
            ("command_type_t", size_of::<u8>(), align_of::<u8>()),
            ("morloc_serial_type", size_of::<SerialType>(), align_of::<SerialType>()),
            ("morloc_expression_type", size_of::<MorlocExpressionType>(), align_of::<MorlocExpressionType>()),
            ("morloc_app_expression_type", size_of::<MorlocAppExpressionType>(), align_of::<MorlocAppExpressionType>()),
            ("morloc_pattern_type", size_of::<MorlocPatternType>(), align_of::<MorlocPatternType>()),
            ("manifest_arg_kind_t", size_of::<ManifestArgKind>(), align_of::<ManifestArgKind>()),
            ("daemon_method_t", size_of::<crate::http_ffi::DaemonMethod>(), align_of::<crate::http_ffi::DaemonMethod>()),
        ]
    }

    /// Header types with no field-by-field Rust twin, and why.
    const OPAQUE: &[(&str, &str)] = &[
        ("shm_t", "incomplete"),
        ("block_header_t", "incomplete"),
        ("pool_state_t", "incomplete"),
        ("struct ArrowSchema", "arrow-rs owns the Rust side"),
        ("struct ArrowArray", "arrow-rs owns the Rust side"),
        ("struct ArrowArrayStream", "arrow-rs owns the Rust side"),
    ];

    /// Rust union members the header leaves out, and why.
    const RUST_ONLY_MEMBERS: &[(&str, &str, &str)] = &[("PacketCommand", "raw", "a byte view of the command")];

    /// The member names of each `#[repr(C)]` union declared in the runtime
    /// and its types crate.
    fn rust_unions() -> HashMap<String, Vec<String>> {
        struct Unions(HashMap<String, Vec<String>>);
        impl<'ast> syn::visit::Visit<'ast> for Unions {
            fn visit_item_union(&mut self, u: &'ast syn::ItemUnion) {
                let names = u.fields.named.iter().map(|f| f.ident.as_ref().unwrap().to_string()).collect();
                self.0.insert(u.ident.to_string(), names);
            }
        }
        let mut unions = Unions(HashMap::new());
        let root = Path::new(env!("CARGO_MANIFEST_DIR")).parent().unwrap();
        for krate in ["morloc-runtime", "morloc-runtime-types"] {
            let mut todo = vec![root.join(krate).join("src")];
            while let Some(dir) = todo.pop() {
                for e in std::fs::read_dir(&dir).unwrap() {
                    let path = e.unwrap().path();
                    if path.is_dir() {
                        todo.push(path);
                    } else if path.extension().is_some_and(|x| x == "rs") {
                        let file = syn::parse_file(&std::fs::read_to_string(&path).unwrap()).unwrap();
                        syn::visit::Visit::visit_file(&mut unions, &file);
                    }
                }
            }
        }
        unions.0
    }

    fn type_problems(h: &Header, p: &Probe) -> Vec<String> {
        let mut problems = Vec::new();
        let unions = rust_unions();
        let mut placed: HashSet<&str> = OPAQUE.iter().map(|(n, _)| *n).collect();
        for t in twins() {
            placed.insert(t.c);
            let Some(a) = h.aggregates.iter().find(|a| a.name == t.c) else {
                problems.push(format!("{}: has a Rust twin but morloc.h does not define it", t.c));
                continue;
            };
            if t.union.is_some() != a.union {
                problems.push(format!("{}: twinned as {} but morloc.h declares a {}", t.c, if t.union.is_some() { "a union" } else { "a struct" }, if a.union { "union" } else { "struct" }));
            }
            if let Some(u) = t.union {
                let declared: Vec<&str> = unions.get(u).map(|m| m.iter().map(String::as_str).collect()).unwrap_or_default();
                let skipped = RUST_ONLY_MEMBERS.iter().filter(|(n, _, _)| *n == u).map(|(_, m, _)| *m);
                let listed: Vec<&str> = t.rust_fields.iter().copied().chain(skipped).collect();
                let mut want = declared.clone();
                let mut got = listed.clone();
                want.sort();
                got.sort();
                if want.is_empty() || want != got {
                    problems.push(format!("{}: Rust union {u} has members {declared:?} but the twin lists {listed:?}", t.c));
                }
            }
            let names: Vec<&str> = t.fields.iter().map(|f| f.0).collect();
            if names != a.fields {
                problems.push(format!("{}: fields are {:?} in morloc.h but {names:?} in Rust", t.c, a.fields));
                continue;
            }
            if p.types[t.c] != (t.size, t.align) {
                problems.push(format!("{}: size and alignment are {:?} in morloc.h but {:?} in Rust", t.c, p.types[t.c], (t.size, t.align)));
            }
            for (name, offset, size) in &t.fields {
                let got = p.fields[&(t.c.to_string(), name.to_string())];
                if got != (*offset, *size) {
                    problems.push(format!("{}.{name}: offset and size are {got:?} in morloc.h but {:?} in Rust", t.c, (offset, size)));
                }
            }
            if a.union && t.fields.iter().any(|f| f.1 != 0) {
                problems.push(format!("{}: a union member is not at offset 0 in Rust", t.c));
            }
        }
        let fn_ptr = (size_of::<Option<unsafe extern "C" fn()>>(), align_of::<Option<unsafe extern "C" fn()>>());
        let scalars = scalar_twins().into_iter().chain(FN_TYPES.iter().map(|n| (*n, fn_ptr.0, fn_ptr.1)));
        for (name, size, align) in scalars {
            placed.insert(name);
            if p.types.get(name) != Some(&(size, align)) {
                problems.push(format!("{name}: size and alignment are {:?} in morloc.h but {:?} in Rust", p.types.get(name), (size, align)));
            }
        }
        let declared: Vec<&str> = h
            .aggregates
            .iter()
            .map(|a| a.name.as_str())
            .chain(h.scalars.iter().chain(&h.fn_types).chain(&h.incomplete).map(String::as_str))
            .collect();
        for name in &declared {
            if !placed.contains(name) {
                problems.push(format!("{name}: declared in morloc.h but neither twinned with a Rust type nor listed here"));
            }
        }
        for name in placed {
            if !declared.contains(&name) {
                problems.push(format!("{name}: listed here but morloc.h does not declare it"));
            }
        }
        problems
    }

    #[test]
    fn every_header_type_matches_its_rust_twin() {
        let h = header();
        let mut problems: Vec<String> = [Lang::C, Lang::Cxx]
            .into_iter()
            .flat_map(|lang| type_problems(&h, &probe(&h, lang, "types")).into_iter().map(move |e| format!("{lang:?}: {e}")))
            .collect();
        problems.sort();
        assert!(problems.is_empty(), "morloc.h types disagree with the Rust runtime:\n{}", problems.join("\n"));
    }
}
