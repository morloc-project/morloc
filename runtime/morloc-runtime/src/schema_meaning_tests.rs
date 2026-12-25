//! A schema means the tree it unfolds to (FMT-12): what the runtime does
//! with a value may not depend on how its schema text is spelled, and every
//! walker survives the deepest tree a parse can produce (FMT-13).

use crate::schema::{parse_schema, schemas_compatible, Schema, SerialType};

/// The accepted rows of the shared corpus: input, canonical, hint-free.
fn corpus() -> Vec<(String, String, String)> {
    let mut rows = Vec::new();
    for line in include_str!("../../morloc-runtime-types/tests/schema-canonical.tsv").lines() {
        if line.is_empty() || line.starts_with('#') {
            continue;
        }
        let cols: Vec<&str> = line.split('\t').collect();
        assert_eq!(cols.len(), 3, "malformed corpus row {line:?}");
        if cols[1] == "refuse" || cols[2] == "refuse" {
            assert_eq!((cols[1], cols[2]), ("refuse", "refuse"), "malformed corpus row {line:?}");
            continue;
        }
        let canonical = if cols[1] == "=" { cols[0] } else { cols[1] };
        let general = if cols[2] == "=" { canonical } else { cols[2] };
        rows.push((cols[0].to_string(), canonical.to_string(), general.to_string()));
    }
    rows
}

/// A JSON value of type `s`, or None for a type this does not sample
/// (tables, handles, or no finite value within the budget). Each
/// back-reference followed spends one unit of `fuel`; with none left,
/// lists are empty, optionals null, and a variant takes an arm that does
/// not recurse.
fn sample(s: &Schema, fuel: usize) -> Option<String> {
    let mut budget = 100_000usize;
    sample_in(s, &mut Vec::new(), fuel, &mut budget, 0)
}

fn recurses(s: &Schema) -> bool {
    s.serial_type == SerialType::Recur || s.parameters.iter().any(recurses)
}

fn sample_in<'a>(s: &'a Schema, env: &mut Vec<&'a Schema>, fuel: usize, budget: &mut usize, depth: usize) -> Option<String> {
    *budget = budget.checked_sub(1)?;
    if depth > 600 {
        return None;
    }
    if s.serial_type == SerialType::Recur {
        let name = s.name.as_deref()?;
        let decl = *env.iter().rev().find(|d| d.name.as_deref() == Some(name))?;
        let scope = env.len();
        let out = sample_in(decl, env, fuel.saturating_sub(1), budget, depth + 1);
        env.truncate(scope);
        return out;
    }
    let declares = s.name.is_some();
    if declares {
        env.push(s);
    }
    let out = sample_node(s, env, fuel, budget, depth);
    if declares {
        env.pop();
    }
    out
}

fn sample_node<'a>(s: &'a Schema, env: &mut Vec<&'a Schema>, fuel: usize, budget: &mut usize, depth: usize) -> Option<String> {
    let depth = depth + 1;
    let kids = |env: &mut Vec<&'a Schema>, budget: &mut usize, ps: &'a [Schema]| -> Option<Vec<String>> {
        ps.iter().map(|p| sample_in(p, env, fuel, budget, depth)).collect()
    };
    Some(match s.serial_type {
        SerialType::Nil => "null".into(),
        SerialType::Bool => "true".into(),
        SerialType::Sint8 | SerialType::Sint16 | SerialType::Sint32 | SerialType::Sint64 => "-3".into(),
        SerialType::Uint8 | SerialType::Uint16 | SerialType::Uint32 | SerialType::Uint64 => "5".into(),
        SerialType::Int => "123456789012345678901234567890".into(),
        SerialType::Float32 | SerialType::Float64 => "1.5".into(),
        SerialType::String => "\"s\"".into(),
        SerialType::Enum => format!("{:?}", s.keys.first()?),
        SerialType::Alphabet => serde_json::to_string(&char::from(s.alphabet_symbols().next()?).to_string()).ok()?,
        SerialType::Array if s.parameters[0].serial_type == SerialType::Alphabet => {
            let c = char::from(s.parameters[0].alphabet_symbols().next()?);
            serde_json::to_string(&std::iter::repeat(c).take(s.offsets.first().copied().unwrap_or(1)).collect::<String>()).ok()?
        }
        SerialType::Array => {
            let n = match s.offsets.first() {
                Some(&n) => n,
                None if fuel > 0 => 1,
                None => 0,
            };
            if n == 0 {
                return Some("[]".into());
            }
            let elem = sample_in(&s.parameters[0], env, fuel, budget, depth)?;
            format!("[{}]", vec![elem; n].join(","))
        }
        SerialType::Optional => {
            if fuel > 0 {
                sample_in(&s.parameters[0], env, fuel, budget, depth)?
            } else {
                "null".into()
            }
        }
        SerialType::Tuple => format!("[{}]", kids(env, budget, &s.parameters)?.join(",")),
        SerialType::Map => {
            let vs = kids(env, budget, &s.parameters)?;
            let fields: Vec<String> = s.keys.iter().zip(vs).map(|(k, v)| format!("{k:?}:{v}")).collect();
            format!("{{{}}}", fields.join(","))
        }
        SerialType::Variant => {
            let arms = s.keys.iter().zip(&s.parameters);
            let (name, arm) = if fuel > 0 {
                arms.max_by_key(|(_, a)| a.parameters.len())?
            } else {
                let mut arms: Vec<_> = arms.collect();
                arms.sort_by_key(|(_, a)| (recurses(a), a.parameters.len()));
                arms.into_iter().next()?
            };
            if arm.parameters.is_empty() {
                format!("{name:?}")
            } else {
                format!("{{{name:?}:[{}]}}", kids(env, budget, &arm.parameters)?.join(","))
            }
        }
        SerialType::Table | SerialType::IFile | SerialType::OStream | SerialType::IStream | SerialType::Recur => return None,
    })
}

fn hash_of(json: &str, schema: &Schema) -> u64 {
    let ptr = crate::json::read_json_with_schema(json, schema)
        .unwrap_or_else(|e| panic!("{json} does not read: {e}"));
    let h = crate::cache::hash_voidstar_value(ptr, schema, 0).unwrap();
    crate::shm::shfree(ptr).unwrap();
    h
}

/// INTR-8: a value hashes the same under every spelling of its type, and
/// an element of a list hashes as it does at the root.
#[test]
fn a_value_hashes_the_same_under_every_spelling_of_its_type() {
    let _shm = crate::init_test_shm();
    let mut checked = 0;
    let mut bad = Vec::new();
    for (input, canonical, general) in corpus() {
        if !input.contains('&') {
            continue;
        }
        let root = parse_schema(&canonical).unwrap();
        for fuel in 1..4 {
            let Some(json) = sample(&root, fuel) else { continue };
            let want = hash_of(&json, &root);
            for text in [&input, &general] {
                let got = hash_of(&json, &parse_schema(text).unwrap());
                if got != want {
                    bad.push(format!("{json} under {text:?} and {canonical:?}"));
                }
            }
            for text in [&input, &canonical] {
                let Ok(list) = parse_schema(&format!("a{text}")) else { continue };
                if hash_of(&json, &list.parameters[0]) != want {
                    bad.push(format!("{json} as an element of a{text:?} and under {canonical:?}"));
                }
            }
            checked += 1;
        }
    }
    assert!(checked > 40, "only {checked} values were checked");
    assert!(bad.is_empty(), "{} values hash two ways:\n{}", bad.len(), bad.join("\n"));
}

fn tree_depth(s: &Schema) -> usize {
    1 + s.parameters.iter().map(tree_depth).max().unwrap_or(0)
}

/// Schema texts within the parse limit whose parsed (closed) trees are as
/// deep as this family of shapes reaches: cycles of lists and optionals,
/// which a parse unrolls once, and declared lists nested in records, which
/// it splices into themselves.
fn deep_candidates() -> Vec<String> {
    let mut out = Vec::new();
    for m in [1, 2, 63, 100, 125, 126] {
        for k in [0, 1, 126 - m] {
            out.push(format!("{}&11{}^11", "?".repeat(k), "a".repeat(m)));
            out.push(format!("{}&11{}^11", "a".repeat(k), "?a".repeat(m / 2)));
        }
    }
    for n in [1, 4, 20, 41] {
        let names: Vec<char> = "123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz".chars().collect();
        let mut text = String::from("j");
        for c in names.iter().take(n) {
            text = format!("&1{c}am21x{text}1y^1{c}");
        }
        out.push(text);
    }
    for n in [1, 10, 41] {
        let mut text = String::from("j");
        for _ in 0..n {
            text = format!("&11am21x{text}1y?^11");
        }
        out.push(text);
    }
    out.retain(|t| parse_schema(t).is_ok());
    out
}

/// FMT-13: a parse accepts at most 128 levels, but the tree it builds is
/// deeper (cycles of containers are unrolled, declared containers spliced
/// into their elements); every walker must survive it on a default stack.
#[test]
fn every_walker_survives_the_deepest_closed_tree() {
    let found = std::thread::spawn(|| {
        let _shm = crate::init_test_shm();
        let mut deepest = 0;
        let mut walked = 0;
        for text in deep_candidates() {
            let s = parse_schema(&text).unwrap();
            let depth = tree_depth(&s);
            deepest = deepest.max(depth);
            assert!(schemas_compatible(&s, &parse_schema(&text).unwrap()), "{text}");
            let cs = crate::cschema::CSchema::from_rust(&s);
            // SAFETY: cs was just built from s and is freed once, below.
            let back = unsafe { crate::cschema::CSchema::to_rust(cs) };
            unsafe { crate::cschema::CSchema::free(cs) };
            assert!(schemas_compatible(&s, &back), "{text} through the C mirror");
            let Some(json) = sample(&s, 2) else { continue };
            let ptr = crate::json::read_json_with_schema(&json, &s).unwrap_or_else(|e| panic!("{text}: {e}"));
            crate::voidstar::flatten_to_buffer(ptr, &s).unwrap();
            crate::cache::hash_voidstar_value(ptr, &s, 0).unwrap();
            crate::json::voidstar_to_json_string(ptr, &s).unwrap();
            crate::shm::shfree(ptr).unwrap();
            walked += 1;
        }
        (deepest, walked)
    })
    .join()
    .expect("a walker overflowed the default thread stack");
    let (deepest, walked) = found;
    assert!(walked > 20, "only {walked} trees were walked");
    assert!(deepest > 3 * crate::schema::MAX_SCHEMA_DEPTH / 2, "the deepest closed tree has only {deepest} levels");
    assert!(deepest <= 3 * crate::schema::MAX_SCHEMA_DEPTH + 3, "a closed tree has {deepest} levels");
}

/// FMT-12: a writer writes the text it was given, byte for byte, in the
/// header and in every sub-packet, even when that text is not canonical.
#[test]
fn a_writer_copies_the_root_text() {
    let _shm = crate::own_test_registry();
    let dir = crate::test_support::TempDir::new("writer_copies_text");
    let path = dir.join("trees.idx");
    let given = "a&4Treem24kidsa^4Tree1vj";
    let canonical = "&11am24kids^111vj";
    let batches = ["[{\"kids\":[],\"v\":1}]", "[{\"kids\":[{\"kids\":[],\"v\":2}],\"v\":3}]"];
    crate::test_support::write_stream(&path, given, 0, &batches);
    let bytes = std::fs::read(&path).unwrap();
    let count = |needle: &str| bytes.windows(needle.len()).filter(|w| *w == needle.as_bytes()).count();
    assert_eq!(count(canonical), 0, "the writer rendered its own text");
    assert!(count(given) > batches.len(), "the given text appears {} times", count(given));
}

fn count_in(path: &std::path::Path, needle: &str) -> usize {
    let bytes = std::fs::read(path).unwrap();
    bytes.windows(needle.len()).filter(|w| *w == needle.as_bytes()).count()
}

/// FMT-12: a value appended to a file whose header means its type keeps the
/// file's header, in the header and in every new sub-packet.
#[test]
fn an_append_keeps_the_files_header() {
    let _shm = crate::own_test_registry();
    let dir = crate::test_support::TempDir::new("append_keeps_header");
    let path = dir.join("trees.idx");
    let p = path.to_str().unwrap();
    let file_text = "a&4Treem24kidsa^4Tree1vj";
    let appended = "&11am24kids^111vj";
    let batch = "[{\"kids\":[],\"v\":1}]";
    crate::test_support::write_stream(&path, file_text, 0, &[batch]);
    let header = std::fs::read(&path).unwrap()[..64].to_vec();

    let root = crate::test_support::root(appended);
    let h = crate::stream::append_to_path(p, &root).unwrap();
    let level = crate::compression::CompressionLevel::from_u8(0).unwrap();
    for _ in 0..2 {
        crate::test_support::write_json_batch(h, root.tree(), batch, level);
        crate::stream::shared_flush_buffer(h).unwrap();
    }
    crate::stream::close_handle(h).unwrap();

    assert_eq!(std::fs::read(&path).unwrap()[..64], header[..], "the header changed");
    assert_eq!(count_in(&path, appended), 0, "the appended value's text was written");
    assert_eq!(count_in(&path, file_text), 4, "header and three sub-packets");
}

/// FMT-12: a header holding language hints was written by an older build;
/// every reader refuses it, naming the file.
#[test]
fn a_header_with_hints_is_refused_naming_the_file() {
    let _shm = crate::own_test_registry();
    let dir = crate::test_support::TempDir::new("hinted_header");
    let path = dir.join("old.idx");
    let p = path.to_str().unwrap();
    let plain = "am14wxyzi4";
    let hinted = "a<d>m11xi4";
    crate::test_support::write_stream(&path, plain, 0, &["[{\"wxyz\":1}]"]);
    let bytes = std::fs::read(&path).unwrap();
    let rewritten: Vec<u8> = {
        let mut out = bytes.clone();
        let mut i = 0;
        while i + plain.len() <= out.len() {
            if &out[i..i + plain.len()] == plain.as_bytes() {
                out[i..i + plain.len()].copy_from_slice(hinted.as_bytes());
                i += plain.len();
            } else {
                i += 1;
            }
        }
        out
    };
    assert_ne!(rewritten, bytes);
    std::fs::write(&path, &rewritten).unwrap();

    let failures = [
        ("IStream", crate::stream::open_istream(p).map(|_| ())),
        ("IFile", crate::stream::open_ifile(p).map(|_| ())),
        ("@append", crate::stream::append_to_path(p, &crate::test_support::root("am11xi4")).map(|_| ())),
        ("IFile check", crate::stream::check_ifile_path(p, &crate::test_support::root("am11xi4"))),
    ];
    for (what, r) in failures {
        let e = r.expect_err(what).to_string();
        assert!(e.contains(p) && e.contains("older build"), "{what}: {e}");
    }
    assert_eq!(std::fs::read(&path).unwrap(), rewritten, "a refused append changed the file");
}

/// FMT-12: a concatenation of files whose headers spell one type two ways
/// carries the first header's text in every sub-packet.
#[test]
fn a_concatenation_carries_the_first_header_in_every_sub_packet() {
    let _shm = crate::own_test_registry();
    let dir = crate::test_support::TempDir::new("concat_spellings");
    let (a, b, d) = (dir.join("a.idx"), dir.join("b.idx"), dir.join("d.idx"));
    let first = "a&4Treem24kidsa^4Tree1vj";
    let second = "&11am24kids^111vj";
    let batches = ["[{\"kids\":[],\"v\":1}]", "[{\"kids\":[{\"kids\":[],\"v\":2}],\"v\":3}]"];
    crate::test_support::write_stream(&a, first, 0, &batches);
    crate::test_support::write_stream(&b, second, 3, &batches);
    crate::stream::concat_files(&[a.to_str().unwrap(), b.to_str().unwrap()], d.to_str().unwrap()).unwrap();
    assert_eq!(count_in(&d, second), 0, "a copied sub-packet kept its own spelling");
    assert_eq!(count_in(&d, first), 5, "header and four sub-packets");
    let h = crate::stream::open_ifile(d.to_str().unwrap()).unwrap();
    assert_eq!(crate::stream::handle_length(h).unwrap(), 4);
    crate::stream::close_handle(h).unwrap();
    let list = parse_schema(second).unwrap();
    let v = crate::stream::shared_load_stream_file_as_array(d.to_str().unwrap(), Some(&crate::test_support::root(second))).unwrap();
    let json = crate::json::voidstar_to_json_string(v, &list).unwrap();
    crate::shm::shfree(v).unwrap();
    let one = "{\"kids\":[],\"v\":1},{\"kids\":[{\"kids\":[],\"v\":2}],\"v\":3}";
    assert_eq!(json, format!("[{one},{one}]"));
}

/// Rewrites the metadata entry around every copy of `text` after the first.
fn edit_subpacket_schema_entries(path: &std::path::Path, text: &str, edit: impl Fn(&mut [u8])) {
    let mut bytes = std::fs::read(path).unwrap();
    let at: Vec<usize> = (0..=bytes.len() - text.len()).filter(|&i| &bytes[i..i + text.len()] == text.as_bytes()).collect();
    assert!(at.len() > 1, "{text} has no sub-packet entries");
    for &i in &at[1..] {
        edit(&mut bytes[i - 8..i]);
    }
    std::fs::write(path, bytes).unwrap();
}

/// FMT-12: a concatenation gives the header's text to a sub-packet whose
/// metadata holds none.
#[test]
fn a_concatenation_gives_the_header_to_a_sub_packet_without_one() {
    let _shm = crate::own_test_registry();
    let dir = crate::test_support::TempDir::new("concat_no_schema_entry");
    let (a, b, d) = (dir.join("a.idx"), dir.join("b.idx"), dir.join("d.idx"));
    let first = "a&4Treem24kidsa^4Tree1vj";
    let second = "&11am24kids^111vj";
    let batches = ["[{\"kids\":[],\"v\":1}]", "[{\"kids\":[{\"kids\":[],\"v\":2}],\"v\":3}]"];
    crate::test_support::write_stream(&a, first, 0, &batches);
    crate::test_support::write_stream(&b, second, 3, &batches);
    edit_subpacket_schema_entries(&a, first, |e| e[..3].fill(0));
    edit_subpacket_schema_entries(&b, second, |e| e[3] = morloc_runtime_types::packet::METADATA_TYPE_UNMARKED);
    crate::stream::concat_files(&[a.to_str().unwrap(), b.to_str().unwrap()], d.to_str().unwrap()).unwrap();
    assert_eq!(count_in(&d, first), 5, "header and four sub-packets");
    let list = parse_schema(first).unwrap();
    let v = crate::stream::shared_load_stream_file_as_array(d.to_str().unwrap(), Some(&crate::test_support::root(first))).unwrap();
    let json = crate::json::voidstar_to_json_string(v, &list).unwrap();
    crate::shm::shfree(v).unwrap();
    let one = "{\"kids\":[],\"v\":1},{\"kids\":[{\"kids\":[],\"v\":2}],\"v\":3}";
    assert_eq!(json, format!("[{one},{one}]"));
}

/// FMT-12: everything in a file means the type its header names, so a file
/// of fixed-length arrays takes no arrays of open length, by concatenation
/// or by append.
#[test]
fn a_file_of_fixed_length_arrays_takes_no_open_length_arrays() {
    let _shm = crate::own_test_registry();
    let dir = crate::test_support::TempDir::new("fixed_length_writes");
    let (a, b, d) = (dir.join("a.idx"), dir.join("b.idx"), dir.join("d.idx"));
    crate::test_support::write_stream(&a, "aa:3i4", 0, &["[[1,2,3]]"]);
    crate::test_support::write_stream(&b, "aai4", 0, &["[[1,2,3,4,5]]"]);
    let before = std::fs::read(&a).unwrap();
    for (x, y) in [(&a, &b), (&b, &a)] {
        let e = crate::stream::concat_files(&[x.to_str().unwrap(), y.to_str().unwrap()], d.to_str().unwrap()).unwrap_err();
        assert!(e.to_string().contains("schema mismatch"), "{e}");
        assert!(!d.exists(), "a refused concatenation wrote its output");
    }
    for (path, text) in [(&a, "aai4"), (&b, "aa:3i4")] {
        let e = crate::stream::append_to_path(path.to_str().unwrap(), &crate::test_support::root(text)).unwrap_err();
        assert!(e.to_string().contains(path.to_str().unwrap()), "{e}");
    }
    assert_eq!(std::fs::read(&a).unwrap(), before, "a refused append changed the file");
}

/// FMT-12: a view's output keeps the input's header.
#[test]
fn a_view_keeps_the_input_header() {
    let _shm = crate::own_test_registry();
    let dir = crate::test_support::TempDir::new("view_header");
    let input = dir.join("in.idx");
    let file_text = "a&4Treem24kidsa^4Tree1vj";
    crate::test_support::write_stream(&input, file_text, 0, &["[{\"kids\":[],\"v\":1}]"]);
    let out = dir.join("out.idx");
    crate::stream::shared_view_stream_to_stream(input.to_str().unwrap(), out.to_str().unwrap(), 0).unwrap();
    assert_eq!(count_in(&out, file_text), 2, "header and one sub-packet");
}

/// An open writes the hint-free text of the root it is given. A part of a
/// type has no text to write, and only a binding defect passes one, so it
/// ends the process even inside a catch scope.
#[test]
fn an_open_writes_the_text_of_its_root() {
    use crate::cschema::CSchema;
    use std::ffi::CString;
    let _shm = crate::own_test_registry();
    let dir = crate::test_support::TempDir::new("open_roots");
    let table = crate::cschema::schema_table(&[("a<dict>m24kinds2idj", Some("am24kinds2idj"))]).unwrap();
    let root = table[0] as *const CSchema;
    let path = dir.join("out.idx");
    let p = CString::new(path.to_str().unwrap()).unwrap();
    let mut err = std::ptr::null_mut();
    let h = unsafe { crate::intrinsics::mlc_open_ostream(root, p.as_ptr(), &mut err) };
    assert!(h >= 0, "{}", unsafe { crate::error::take_reason(err) });
    crate::stream::close_handle(h).unwrap();
    assert_eq!(count_in(&path, "am24kinds2idj"), 1, "the header holds the root's text");
    assert_eq!(count_in(&path, "<dict>"), 0, "a hint was written");
}

#[test]
fn a_part_passed_to_an_open_ends_the_process() {
    use crate::test_support::{child_test, rerun};
    for (open, child) in [
        ("mlc_open_ostream", child_test!(child_opens_a_part_for_writing)),
        ("mlc_append", child_test!(child_opens_a_part_to_append)),
        ("mlc_open_istream", child_test!(child_opens_a_part_for_reading)),
        ("mlc_open_ifile", child_test!(child_opens_a_part_as_an_ifile)),
    ] {
        assert_eq!(rerun(child, &[]), morloc_runtime_types::panic::PANIC_EXIT_STATUS, "{open}");
    }
}

type Open = unsafe fn(*const crate::cschema::CSchema, *const std::ffi::c_char, *mut *mut std::ffi::c_char) -> i64;

fn open_a_part(open: Open) {
    use crate::cschema::CSchema;
    if !crate::test_support::is_test_child() {
        return;
    }
    crate::panic_ffi::install(None);
    let _shm = crate::own_test_registry();
    let table = crate::cschema::schema_table(&[("am24kinds2idj", None)]).unwrap();
    let part = unsafe { *(*table[0]).parameters } as *const CSchema;
    let mut err = std::ptr::null_mut();
    let _ = morloc_runtime_types::panic::catch(|| unsafe { open(part, c"/nonexistent/out.idx".as_ptr(), &mut err) });
    unsafe { libc::_exit(42) };
}

#[test]
#[ignore]
fn child_opens_a_part_for_writing() {
    open_a_part(crate::intrinsics::mlc_open_ostream);
}

#[test]
#[ignore]
fn child_opens_a_part_to_append() {
    open_a_part(crate::intrinsics::mlc_append);
}

#[test]
#[ignore]
fn child_opens_a_part_for_reading() {
    open_a_part(crate::intrinsics::mlc_open_istream);
}

#[test]
#[ignore]
fn child_opens_a_part_as_an_ifile() {
    open_a_part(crate::intrinsics::mlc_open_ifile);
}

/// The cache store writes its root's text into the entry; a part has none,
/// so passing one is a binding defect.
#[test]
fn a_part_passed_to_a_cache_store_ends_the_process() {
    use crate::test_support::{child_test, rerun_output};
    let out = rerun_output(child_test!(child_stores_a_cache_entry_under_a_part), &[]);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(morloc_runtime_types::panic::PANIC_EXIT_STATUS), "{stderr}");
    assert!(stderr.contains("morloc_cache_store: ") && stderr.contains("internal error at morloc-runtime/src/cache.rs") && stderr.contains("part 0 of `am24kinds2idj`"), "{stderr}");
}

/// FMT-12: a cache entry carries the text of the root it was stored under.
#[test]
fn a_cache_entry_carries_the_text_of_its_root() {
    use crate::test_support::{child_test, rerun_output};
    let dir = crate::test_support::TempDir::new("cache_root_text");
    let out = rerun_output(
        child_test!(child_stores_a_cache_entry_under_a_root),
        &[(morloc_runtime_types::env::CACHE_BASE.name, dir.to_str().unwrap())],
    );
    assert_eq!(out.status.code(), Some(0), "{}", String::from_utf8_lossy(&out.stderr));
    let mut files = Vec::new();
    let mut stack = vec![dir.to_path_buf()];
    while let Some(d) = stack.pop() {
        for e in std::fs::read_dir(&d).unwrap() {
            let p = e.unwrap().path();
            if p.is_dir() { stack.push(p) } else { files.push(p) }
        }
    }
    assert_eq!(files.len(), 2, "an indirection and its data file: {files:?}");
    for f in &files {
        assert_eq!(count_in(f, "am24kinds2idj"), 1, "{}", f.display());
        assert_eq!(count_in(f, "<dict>"), 0, "{}", f.display());
    }
}

#[test]
#[ignore]
fn child_stores_a_cache_entry_under_a_root() {
    use crate::cschema::CSchema;
    if !crate::test_support::is_test_child() {
        return;
    }
    let _shm = crate::own_test_registry();
    let table = crate::cschema::schema_table(&[("a<dict>m24kinds2idj", Some("am24kinds2idj"))]).unwrap();
    let root = table[0] as *const CSchema;
    unsafe {
        let v = crate::json::read_json_with_schema(r#"[{"kind":"a","id":1}]"#, CSchema::tree(root)).unwrap();
        let mut err = std::ptr::null_mut();
        let packet = crate::cli::argument_packet(v as *mut std::ffi::c_void, root, &mut err);
        assert!(err.is_null());
        let key = crate::cache::morloc_cache_key_compute(3, [packet as *const u8].as_ptr(), [root].as_ptr(), 1, &mut err);
        assert!(err.is_null(), "{}", crate::error::take_reason(err));
        let size = crate::packet_ffi::morloc_packet_size(packet, &mut err);
        let ok = crate::cache::morloc_cache_store(key, c"label".as_ptr(), packet, size, root, &mut err);
        assert!(ok, "{}", crate::error::take_reason(err));
        let mut n = 0usize;
        let hit = crate::cache::morloc_cache_lookup(key, c"label".as_ptr(), &mut n, &mut err);
        assert!(!hit.is_null() && err.is_null());
        let meta = crate::packet_ffi::read_schema_from_packet_meta(hit).unwrap();
        assert_eq!(std::ffi::CStr::from_ptr(meta).to_str().unwrap(), "am24kinds2idj");
    }
    unsafe { libc::_exit(0) };
}

/// The debug trace runs inside a catch: a part's argument is noted in its
/// entry as not recorded, a null one as failed, and the user's exception
/// goes on.
#[test]
fn a_debug_frame_under_a_part_or_null_is_recorded_as_failed() {
    use crate::test_support::{child_test, rerun};
    assert_eq!(rerun(child_test!(child_records_a_debug_frame_under_a_part), &[]), 0);
}

fn with_a_part(f: unsafe fn(*const crate::cschema::CSchema)) {
    use crate::cschema::CSchema;
    if !crate::test_support::is_test_child() {
        return;
    }
    crate::panic_ffi::install(None);
    let _shm = crate::own_test_registry();
    let table = crate::cschema::schema_table(&[("am24kinds2idj", None)]).unwrap();
    let part = unsafe { *(*table[0]).parameters } as *const CSchema;
    let _ = morloc_runtime_types::panic::catch(|| unsafe { f(part) });
    unsafe { libc::_exit(42) };
}

#[test]
#[ignore]
fn child_stores_a_cache_entry_under_a_part() {
    with_a_part(|part| unsafe {
        let packet = [0u8; 64];
        let mut err = std::ptr::null_mut();
        crate::cache::morloc_cache_store(1, c"label".as_ptr(), packet.as_ptr(), packet.len(), part, &mut err);
    });
}

#[test]
#[ignore]
fn child_records_a_debug_frame_under_a_part() {
    use crate::cschema::CSchema;
    if !crate::test_support::is_test_child() {
        return;
    }
    crate::panic_ffi::install(None);
    let _shm = crate::own_test_registry();
    let table = crate::cschema::schema_table(&[("am24kinds2idj", None)]).unwrap();
    let part = unsafe { *(*table[0]).parameters } as *const CSchema;
    let packet = [0u8; 64];
    let packets = [packet.as_ptr(), packet.as_ptr()];
    let schemas = [part, std::ptr::null()];
    let trace = unsafe {
        crate::debug::morloc_debug_record_frame(1, std::ptr::null(), std::ptr::null(), std::ptr::null(), packets.as_ptr(), schemas.as_ptr(), 2);
        let t = crate::debug::morloc_debug_drain_frames();
        assert!(!t.is_null(), "no trace");
        let text = std::ffi::CStr::from_ptr(t).to_string_lossy().into_owned();
        libc::free(t as *mut libc::c_void);
        text
    };
    assert!(trace.contains("arg[0] :: ? (not recorded: ") && trace.contains("part 0 of `am24kinds2idj`"), "{trace}");
    assert!(trace.contains("arg[1] :: ? (serialize failed)"), "{trace}");
    unsafe { libc::_exit(0) };
}

/// A path field in voidstar form, as a pool receives an IFile argument.
fn path_field(path: &str) -> [u8; 16] {
    use morloc_runtime_types::stream_handle as sh;
    let block = crate::shm::shmalloc(sh::path_suballoc_size(path.len())).unwrap();
    unsafe { sh::write_path_suballoc(block, path.as_bytes()) };
    let mut field = [0u8; 16];
    unsafe { sh::write_field(field.as_mut_ptr(), sh::TAG_PATH, sh::path_payload(crate::shm::abs2rel(block).unwrap())) };
    field
}

/// FMT-9: a handle argument is opened against the storage its handle node
/// carries; a handle passed on is checked against it by meaning.
#[test]
fn a_handle_argument_is_checked_against_the_storage_of_its_node() {
    use crate::cschema::CSchema;
    use morloc_runtime_types::packet::MLC_KIND_IFILE;
    use morloc_runtime_types::stream_handle as sh;
    let _shm = crate::own_test_registry();
    let dir = crate::test_support::TempDir::new("handle_node");
    let path = dir.join("ints.idx");
    let p = path.to_str().unwrap();
    crate::test_support::write_stream(&path, "ai4", 0, &["[1,2,3]"]);
    let node = |text: &str| CSchema::from_root(&crate::test_support::root(text)) as *const CSchema;
    let read = |field: &[u8; 16], node: *const CSchema| {
        let mut err = std::ptr::null_mut();
        let h = unsafe {
            crate::intrinsics::mlc_read_handle_voidstar(field.as_ptr() as *const _, crate::voidstar::MorlocSpace::SHM, MLC_KIND_IFILE, node, &mut err)
        };
        if h < 0 { Err(unsafe { crate::error::take_reason(err) }.to_string()) } else { Ok(h) }
    };
    let by_path = path_field(p);
    let h = read(&by_path, node("F3ai4")).unwrap();
    assert_eq!(crate::stream::handle_length(h).unwrap(), 3);
    let e = read(&by_path, node("F3ai8")).unwrap_err();
    assert!(e.contains("schema mismatch") && e.contains(p), "{e}");

    let mut by_handle = [0u8; 16];
    unsafe { sh::write_field(by_handle.as_mut_ptr(), sh::TAG_HANDLE, sh::handle_payload(h)) };
    assert_eq!(read(&by_handle, node("F3ai4")).unwrap(), h);
    let e = read(&by_handle, node("F3ai8")).unwrap_err();
    assert!(e.contains("a handle to 'ai4' was passed where 'ai8' is expected"), "{e}");
    crate::stream::close_handle(h).unwrap();
}

/// FMT-12: a @load of a stream file of another type names the requested
/// root by its own text, not a rendering of its tree.
#[test]
fn a_load_of_another_type_names_the_requested_root_by_its_text() {
    let _shm = crate::own_test_registry();
    let dir = crate::test_support::TempDir::new("load_mismatch_text");
    let path = dir.join("s.idx");
    crate::test_support::write_stream(&path, "as", 0, &["[\"a\"]"]);
    let requested = morloc_runtime_types::schema::SchemaRoot::compiled("a<x>m11xi4", Some("a&1Xm11xi4")).unwrap();
    let e = crate::stream::shared_load_stream_file_as_array(path.to_str().unwrap(), Some(&requested))
        .expect_err("a file of another type was loaded")
        .to_string();
    assert!(e.contains("requested `a&1Xm11xi4`") && e.contains("schema `as`"), "{e}");
}

/// INTR-8, FMT-12: two types may give equal values one hash, but each
/// cache entry is read back under the type it was stored under.
#[test]
fn equal_hashes_of_two_types_keep_their_own_cache_entries() {
    use crate::test_support::{child_test, rerun_output};
    let dir = crate::test_support::TempDir::new("cache_two_types");
    let out = rerun_output(
        child_test!(child_stores_equal_hashes_of_two_types),
        &[(morloc_runtime_types::env::CACHE_BASE.name, dir.to_str().unwrap())],
    );
    assert_eq!(out.status.code(), Some(0), "{}", String::from_utf8_lossy(&out.stderr));
}

#[test]
#[ignore]
fn child_stores_equal_hashes_of_two_types() {
    use crate::cschema::CSchema;
    if !crate::test_support::is_test_child() {
        return;
    }
    let _shm = crate::own_test_registry();
    let pairs = [
        ("&11m24headi84tail?^11", "m24headi84tail?m24headi84tail?i8", r#"{"head":1,"tail":{"head":2,"tail":null}}"#),
        ("m11ai8", "m11bi8", r#"{"a":7}"#),
    ];
    let mut bad = Vec::new();
    for (k, (first, second, json)) in pairs.iter().enumerate() {
        let table = crate::cschema::schema_table(&[(first, None), (second, None)]).unwrap();
        let json2 = if *first == "m11ai8" { r#"{"b":7}"# } else { json };
        let mut hashes = Vec::new();
        for (i, (root, text)) in [(table[0] as *const CSchema, json), (table[1] as *const CSchema, &json2)].into_iter().enumerate() {
            unsafe {
                let v = crate::json::read_json_with_schema(text, CSchema::tree(root)).unwrap();
                hashes.push(crate::cache::hash_voidstar_value(v as *const u8, CSchema::tree(root), 0).unwrap());
                let mut err = std::ptr::null_mut();
                let packet = crate::cli::argument_packet(v as *mut std::ffi::c_void, root, &mut err);
                assert!(err.is_null());
                let size = crate::packet_ffi::morloc_packet_size(packet, &mut err);
                let key = (10 * k + i) as u64;
                let ok = crate::cache::morloc_cache_store(key, c"label".as_ptr(), packet, size, root, &mut err);
                assert!(ok, "{}", crate::error::take_reason(err));
            }
        }
        assert_eq!(hashes[0], hashes[1], "{first} and {second} were meant to share a hash");
        unsafe {
            let root = table[1] as *const CSchema;
            let mut err = std::ptr::null_mut();
            let mut n = 0usize;
            let hit = crate::cache::morloc_cache_lookup((10 * k + 1) as u64, c"label".as_ptr(), &mut n, &mut err);
            assert!(!hit.is_null() && err.is_null(), "{}", crate::error::take_reason(err));
            let v = crate::packet_ffi::get_morloc_data_packet_value(hit, root, &mut err);
            if v.is_null() {
                bad.push(format!("{second} after {first}: refused: {}", crate::error::take_reason(err)));
                continue;
            }
            let got = crate::json::voidstar_to_json_string(v as _, CSchema::tree(root)).unwrap();
            if got != json2 {
                bad.push(format!("{second} after {first}: read {got}, stored {json2}"));
            }
        }
    }
    assert!(bad.is_empty(), "{}", bad.join("\n"));
    unsafe { libc::_exit(0) };
}

/// FMT-9: an IFile read at a fixed element length checks each element it
/// reads, and one process reads a handle at one set of fixed lengths.
#[test]
fn an_ifile_read_at_a_fixed_length_checks_it() {
    let _shm = crate::own_test_registry();
    let dir = crate::test_support::TempDir::new("ifile_fixed_length");
    let path = dir.join("rows.idx");
    let p = path.to_str().unwrap();
    crate::test_support::write_stream(&path, "aai8", 0, &["[[1,2,3],[4,5]]"]);
    let fixed = crate::test_support::root("aa:3i8");
    let h = crate::stream::open_typed(p, morloc_runtime_types::packet::MLC_KIND_IFILE, &fixed).unwrap();
    let first = crate::stream::ifile_bracket_slice_with_tail(h, Some(0), Some(1), None, &[]).unwrap();
    let _ = crate::shm::shfree(first);
    let both = crate::stream::ifile_bracket_slice_with_tail(h, Some(0), Some(2), None, &[]);
    assert!(both.is_err(), "an element of length 2 was read at length 3");
    assert!(crate::stream::ifile_bracket_index(h, 1).is_err(), "an indexed element of length 2 was read at length 3");
    assert!(crate::stream::check_handle_type(h, morloc_runtime_types::packet::MLC_KIND_IFILE, &fixed).is_ok());
    let other = crate::stream::check_handle_type(h, morloc_runtime_types::packet::MLC_KIND_IFILE, &crate::test_support::root("aai8"));
    assert!(other.is_err(), "one process read a handle at two fixed lengths");
    crate::stream::close_handle(h).unwrap();
}
