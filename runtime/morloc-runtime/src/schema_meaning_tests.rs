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
#[ignore = "INTR-8 is not implemented: the hash folds in where a cycle is cut"]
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
            let rendered = crate::schema::schema_to_string(&s).unwrap_or_else(|e| panic!("{text}: {e}"));
            assert!(schemas_compatible(&s, &parse_schema(&rendered).unwrap()), "{text} renders as {rendered}");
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
#[ignore = "FMT-12 is not implemented: stream writers re-render the schema"]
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

/// FMT-12: the hint-free text the compiler pairs with each schema it emits
/// is the text the runtime renders from that schema. Reads the pairs a
/// build wrote to the directory MORLOC_TEST_SCHEMA_PAIRS names.
#[test]
#[ignore = "reads the schema pairs that golden builds wrote under MORLOC_TEST_SCHEMA_PAIRS"]
fn the_compiler_hint_free_text_is_the_runtime_rendering() {
    let dir = morloc_runtime_types::env::TEST_SCHEMA_PAIRS.get().expect("MORLOC_TEST_SCHEMA_PAIRS is not set");
    let mut pairs = std::collections::BTreeSet::new();
    for entry in std::fs::read_dir(&dir).unwrap() {
        let text = std::fs::read_to_string(entry.unwrap().path()).unwrap();
        for line in text.lines() {
            let (hinted, general) = line.split_once('\t').unwrap_or_else(|| panic!("malformed pair {line:?}"));
            pairs.insert((hinted.to_string(), general.to_string()));
        }
    }
    assert!(pairs.len() > 100, "only {} pairs were written", pairs.len());
    let mut wrong = Vec::new();
    for (hinted, general) in &pairs {
        for text in [hinted, general] {
            match parse_schema(text).and_then(|s| crate::schema::schema_to_string(&s)) {
                Ok(rendered) if rendered == *general => {}
                Ok(rendered) => wrong.push(format!("{text}: the runtime renders {rendered}, the compiler {general}")),
                Err(e) => wrong.push(format!("{text}: {e}")),
            }
        }
    }
    assert!(wrong.is_empty(), "{} of {} pairs differ:\n{}", wrong.len(), pairs.len(), wrong.join("\n"));
}
