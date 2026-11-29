//! NUL-in-Str guard for cross-pool dispatch.
//!
//! This module re-exports the stateless half (`env_skip_null_check` and
//! `first_null_in_json_text`) from `morloc-runtime-types::null_check` and adds
//! the value-walking guard the pools call here because it calls
//! `shm::rel2abs`, which reads the process-global `VOLUMES` of this
//! crate's `shm` module.
//!
//! The dispatch path uses these checks to reject NUL-bearing Strs at
//! the boundary into languages whose lang.yaml sets
//! `allow_string_null = false` (currently R and C), rather than letting
//! the NUL propagate into user-language code where it would crash
//! inside something like base R's `nchar` with a confusing diagnostic.
//!
//! The check is opt-out at runtime via the `MORLOC_NULL_CHECK=off`
//! environment variable or per-program via the manifest's
//! `unsafe_skip_null_check` flag (set by `morloc make
//! --unsafe-skip-null-check`).

pub use morloc_runtime_types::null_check::*;

use crate::shm::{self, AbsPtr, Array};
use crate::cschema::CSchema;
use crate::schema::SerialType;
use crate::voidstar::{MorlocSpace, Space};
use std::collections::HashMap;
use std::os::raw::{c_char, c_void};

/// C entry point for the cross-pool NUL guard.
///
/// Codegen decides whether a given deserialization needs this: it knows the
/// receiving language and whether the value's type carries a `Str` at all, so
/// the call is only emitted where it can fire. The runtime opt-out
/// (`MORLOC_NULL_CHECK=off`) is honoured here rather than at the call site so
/// every binder gets it for free.
///
/// The schema arrives as the C-ABI `CSchema`, which is what a binder holds
/// after `parse_schema`. It is walked in place: converting to the Rust
/// `Schema` would allocate a tree per call on a path this guard exists to keep
/// cheap, and the native `Schema` is not layout-compatible with the C one, so
/// reading it as one would be undefined.
///
/// Returns a heap-allocated description of the offending slot, which the
/// caller must `free`, or NULL when the value carries no interior NUL.
pub(crate) unsafe fn morloc_first_null_in_value(
    voidstar: *const c_void,
    schema: *const CSchema,
    space: MorlocSpace,
) -> *mut c_char {
    if voidstar.is_null() || schema.is_null() || env_skip_null_check() {
        return std::ptr::null_mut();
    }
    let mut path = String::new();
    match walk_c(voidstar as AbsPtr, schema, &space, &mut path) {
        None => std::ptr::null_mut(),
        Some(p) => match std::ffi::CString::new(p) {
            Ok(c) => libc::strdup(c.as_ptr()),
            Err(_) => std::ptr::null_mut(),
        },
    }
}

/// The kind a C schema node names.
#[inline]
fn kind(s: &CSchema) -> Option<SerialType> {
    SerialType::from_u32(s.serial_type)
}

/// Where a node's name sits in the reported path.
#[derive(Clone, Copy)]
enum Seg {
    Root,
    Index(usize),
    Field(usize),
    Key(*const c_char),
    Some,
    Ctor(*const c_char),
}

/// One node still to scan: its schema and value, the next child to visit,
/// the path length before this node's own segment, and that segment.
#[derive(Clone, Copy)]
struct Todo {
    schema: *const CSchema,
    data: AbsPtr,
    idx: usize,
    path_len: usize,
    seg: Seg,
}

/// Every back-reference in a C schema tree with its declaration: the
/// nearest enclosing node of the same name.
unsafe fn index_recur(s: *const CSchema, decls: &mut Vec<*const CSchema>, out: &mut Vec<(*const CSchema, *const CSchema)>) {
    if s.is_null() {
        return;
    }
    let node = &*s;
    if kind(node) == Some(SerialType::Recur) {
        let name = if node.name.is_null() { None } else { Some(std::ffi::CStr::from_ptr(node.name)) };
        let target = decls
            .iter()
            .rev()
            .find(|d| !(***d).name.is_null() && Some(std::ffi::CStr::from_ptr((***d).name)) == name)
            .copied()
            .unwrap_or(std::ptr::null());
        out.push((s, target));
        return;
    }
    let declares = !node.name.is_null();
    if declares {
        decls.push(s);
    }
    if !node.parameters.is_null() {
        for i in 0..node.size {
            index_recur(*node.parameters.add(i), decls, out);
        }
    }
    if declares {
        decls.pop();
    }
}

/// The schema nodes the walk steps into from `s`.
unsafe fn walked_children(s: &CSchema) -> Vec<*const CSchema> {
    if s.parameters.is_null() {
        return Vec::new();
    }
    let n = match kind(s) {
        Some(SerialType::Array) => s.size.min(1),
        Some(SerialType::Optional) => 1,
        Some(SerialType::Tuple | SerialType::Map | SerialType::Variant) => s.size,
        _ => 0,
    };
    (0..n).map(|i| *s.parameters.add(i) as *const CSchema).filter(|p| !p.is_null()).collect()
}

/// Every node of a C schema tree, children before their parent.
unsafe fn post_order(s: *const CSchema, out: &mut Vec<*const CSchema>) {
    if s.is_null() {
        return;
    }
    for c in walked_children(&*s) {
        post_order(c, out);
    }
    out.push(s);
}

/// For every node of a C schema tree, whether a value of it can hold a
/// String the walk would reach. A back-reference holds one when its
/// declaration does; the least fixed point is taken, since a String must
/// sit at a finite depth.
unsafe fn index_strings(
    schema: *const CSchema,
    recur: &[(*const CSchema, *const CSchema)],
) -> HashMap<*const CSchema, bool> {
    let mut nodes = Vec::new();
    post_order(schema, &mut nodes);
    let mut has: HashMap<*const CSchema, bool> = nodes.iter().map(|n| (*n, false)).collect();
    loop {
        let mut changed = false;
        for n in &nodes {
            let s = &**n;
            let v = match kind(s) {
                Some(SerialType::String) => true,
                Some(SerialType::Recur) => recur
                    .iter()
                    .find(|(r, _)| r == n)
                    .is_some_and(|(_, d)| has.get(d).copied().unwrap_or(false)),
                _ => walked_children(s).iter().any(|c| has.get(c).copied().unwrap_or(false)),
            };
            if v != has[n] {
                has.insert(*n, v);
                changed = true;
            }
        }
        if !changed {
            return has;
        }
    }
}

#[cfg(test)]
thread_local! {
    static VISITS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

/// Walk a C-ABI schema-typed value looking for the first String slot with an
/// interior NUL. The pending nodes live on a heap stack, so a recursive
/// value of any depth is scanned in bounded stack space; a container leaves
/// a continuation for itself beneath the child it steps into.
unsafe fn walk_c(
    ptr: AbsPtr,
    schema: *const CSchema,
    space: &MorlocSpace,
    path: &mut String,
) -> Option<String> {
    let mut recur: Vec<(*const CSchema, *const CSchema)> = Vec::new();
    let mut decls = Vec::new();
    index_recur(schema, &mut decls, &mut recur);
    let strings = index_strings(schema, &recur);
    let holds_string = |s: *const CSchema| strings.get(&s).copied().unwrap_or(true);
    if !holds_string(schema) {
        return None;
    }
    let mut stack: Vec<Todo> = vec![Todo { schema, data: ptr, idx: 0, path_len: 0, seg: Seg::Root }];
    while let Some(mut t) = stack.pop() {
        #[cfg(test)]
        VISITS.with(|v| v.set(v.get() + 1));
        if !holds_string(t.schema) {
            continue;
        }
        path.truncate(t.path_len);
        match t.seg {
            Seg::Root => {}
            Seg::Index(i) => {
                path.push('[');
                path.push_str(&i.to_string());
                path.push(']');
            }
            Seg::Field(i) => {
                path.push('.');
                path.push_str(&i.to_string());
            }
            Seg::Key(k) => {
                path.push('.');
                path.push_str(&std::ffi::CStr::from_ptr(k).to_string_lossy());
            }
            Seg::Some => path.push_str("(some)"),
            Seg::Ctor(k) => {
                path.push('.');
                path.push_str(&std::ffi::CStr::from_ptr(k).to_string_lossy());
            }
        }
        // A back-reference is scanned as its declaration.
        let mut s = &*t.schema;
        if kind(s) == Some(SerialType::Recur) {
            let target = recur.iter().find(|(r, _)| *r == t.schema).map_or(std::ptr::null(), |(_, d)| *d);
            if target.is_null() {
                return None;
            }
            t.schema = target;
            s = &*target;
        }
        let here = path.len();
        let k = kind(s);
        match k {
            Some(SerialType::String) => {
                if let Some(r) = check_string(t.data, space, path) {
                    return Some(r);
                }
            }
            Some(SerialType::Array) => {
                let arr = &*(t.data as *const Array);
                if arr.size == 0 || s.size == 0 || s.parameters.is_null() {
                    continue;
                }
                let elem = *s.parameters;
                if elem.is_null() || !holds_string(elem) {
                    continue;
                }
                let elem_width = (*elem).width;
                let Some(n) = arr.size.checked_mul(elem_width) else { continue };
                let Ok(abs) = space.resolve(arr.data, n) else { continue };
                if t.idx < arr.size {
                    let i = t.idx;
                    stack.push(Todo { idx: i + 1, ..t });
                    stack.push(Todo { schema: elem, data: abs.add(i * elem_width), idx: 0, path_len: here, seg: Seg::Index(i) });
                }
            }
            Some(SerialType::Tuple | SerialType::Map) => {
                if s.parameters.is_null() || s.offsets.is_null() {
                    continue;
                }
                if t.idx < s.size {
                    let i = t.idx;
                    stack.push(Todo { idx: i + 1, ..t });
                    let p = *s.parameters.add(i);
                    if p.is_null() {
                        continue;
                    }
                    let off = *s.offsets.add(i);
                    let seg = if k == Some(SerialType::Map) && !s.keys.is_null() && !(*s.keys.add(i)).is_null() {
                        Seg::Key(*s.keys.add(i))
                    } else {
                        Seg::Field(i)
                    };
                    stack.push(Todo { schema: p, data: t.data.add(off), idx: 0, path_len: here, seg });
                }
            }
            Some(SerialType::Optional) => {
                // The slot is one relative pointer; absent is RELNULL.
                let rel = *(t.data as *const shm::RelPtr);
                if rel == shm::RELNULL || s.parameters.is_null() {
                    continue;
                }
                let inner = *s.parameters;
                if inner.is_null() {
                    continue;
                }
                let Ok(abs) = space.resolve(rel, (*inner).width) else { continue };
                stack.push(Todo { schema: inner, data: abs, idx: 0, path_len: here, seg: Seg::Some });
            }
            Some(SerialType::Variant) => {
                // A tag byte, then a relative pointer to the arm's fields.
                let tag = *(t.data as *const u8) as usize;
                if tag >= s.size || s.parameters.is_null() {
                    continue;
                }
                let arm = *s.parameters.add(tag);
                if arm.is_null() {
                    continue;
                }
                let rel = *(t.data.add(8) as *const shm::RelPtr);
                if rel == shm::RELNULL {
                    continue;
                }
                let Ok(abs) = space.resolve(rel, (*arm).width) else { continue };
                let seg = if !s.keys.is_null() && !(*s.keys.add(tag)).is_null() {
                    Seg::Ctor(*s.keys.add(tag))
                } else {
                    Seg::Field(tag)
                };
                stack.push(Todo { schema: arm, data: abs, idx: 0, path_len: here, seg });
            }
            // Stream handles carry a path or a slot id, neither of which can
            // hold an interior NUL. Tables are Arrow buffers, not walked here.
            // Everything else is numeric, boolean, or nil: no string bytes. A
            // back-reference was resolved above. A tag naming no kind cannot
            // come from a schema the runtime parsed.
            Some(
                SerialType::Nil | SerialType::Bool | SerialType::Sint8 | SerialType::Sint16
                | SerialType::Sint32 | SerialType::Sint64 | SerialType::Uint8 | SerialType::Uint16
                | SerialType::Uint32 | SerialType::Uint64 | SerialType::Float32 | SerialType::Float64
                | SerialType::Int | SerialType::Table | SerialType::Recur | SerialType::IFile
                | SerialType::OStream | SerialType::IStream | SerialType::Enum,
            )
            | None => {}
        }
    }
    None
}

unsafe fn check_string(ptr: AbsPtr, space: &MorlocSpace, path: &mut String) -> Option<String> {
    let arr = &*(ptr as *const Array);
    if arr.size == 0 {
        return None;
    }
    let abs = space.resolve(arr.data, arr.size).ok()?;
    // memchr returns non-null on hit. libc is already a runtime dep.
    let hit = libc::memchr(abs as *const libc::c_void, 0, arr.size);
    if hit.is_null() {
        None
    } else {
        let offset = (hit as usize) - (abs as usize);
        Some(format!("{} (byte {} of {})", abbreviate(path), offset, arr.size))
    }
}

/// A path with its middle elided when it is too long to read: a NUL at the
/// bottom of a deep chain would otherwise be reported through a path as
/// long as the chain, whose end, the part that names the slot, is the part
/// a bounded message buffer cuts off.
fn abbreviate(path: &str) -> String {
    const KEEP: usize = 96;
    if path.len() <= 3 * KEEP {
        return path.to_string();
    }
    let starts_segment = |c: char| c == '.' || c == '[';
    let floor = |mut i: usize| {
        while !path.is_char_boundary(i) {
            i -= 1;
        }
        i
    };
    let head_end = path[..floor(KEEP)].rfind(starts_segment).unwrap_or(floor(KEEP));
    let tail_from = floor(path.len() - KEEP);
    let tail_start = tail_from + path[tail_from..].find(starts_segment).unwrap_or(0);
    let elided = path[head_end..tail_start].chars().filter(|&c| starts_segment(c)).count();
    format!("{}[..{} segments..]{}", &path[..head_end], elided, &path[tail_start..])
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::schema::{Schema, SerialType};
    use crate::shm;

    // The schema walker requires SHM to be initialised so that rel2abs
    // succeeds. Tests use the crate-wide helper and hold its guard.
    #[must_use]
    fn setup() -> crate::ArenaShared {
        crate::init_test_shm()
    }

    unsafe fn write_str_to_shm(bytes: &[u8]) -> shm::RelPtr {
        let abs = shm::shmemcpy(bytes.as_ptr(), bytes.len()).expect("shmemcpy");
        shm::abs2rel(abs).expect("abs2rel")
    }

    unsafe fn make_string_slot(bytes: &[u8]) -> Box<Array> {
        let data = if bytes.is_empty() {
            shm::RELNULL
        } else {
            write_str_to_shm(bytes)
        };
        Box::new(Array { size: bytes.len(), data })
    }

    /// The guard as the pools call it: over the C schema, shared memory.
    unsafe fn first_null(ptr: AbsPtr, s: &Schema) -> Option<String> {
        let cs = CSchema::from_rust(s);
        let r = morloc_first_null_in_value(ptr as *const c_void, cs, MorlocSpace::SHM);
        CSchema::free(cs);
        if r.is_null() {
            None
        } else {
            let out = std::ffi::CStr::from_ptr(r).to_string_lossy().into_owned();
            libc::free(r as *mut c_void);
            Some(out)
        }
    }

    #[test]
    fn plain_string_no_nul() {
        let _shm = setup();
        let s = Schema::primitive(SerialType::String);
        unsafe {
            let arr = make_string_slot(b"hello");
            let r = first_null(&*arr as *const Array as AbsPtr, &s);
            assert!(r.is_none(), "expected no NUL hit, got {:?}", r);
        }
    }

    #[test]
    fn plain_string_with_nul() {
        let _shm = setup();
        let s = Schema::primitive(SerialType::String);
        unsafe {
            let arr = make_string_slot(b"abc\0def");
            let r = first_null(&*arr as *const Array as AbsPtr, &s);
            assert!(r.is_some(), "expected NUL hit");
            let path = r.unwrap();
            assert!(path.contains("byte 3"), "path={}", path);
        }
    }

    #[test]
    fn empty_string_no_nul() {
        let _shm = setup();
        let s = Schema::primitive(SerialType::String);
        unsafe {
            let arr = make_string_slot(b"");
            let r = first_null(&*arr as *const Array as AbsPtr, &s);
            assert!(r.is_none());
        }
    }

    /// A NUL reachable only through an optional, a variant payload, or a
    /// recursive record is found, and reported at its path.
    #[test]
    fn nul_behind_optional_variant_and_back_reference() {
        let _shm = setup();
        let nul = format!("[\"a\", \"b{}c\"]", "\\u0000");
        for (schema, json, want) in [
            ("?s", "\"x\\u0000\"", "(some)"),
            ("m11a?s", "{\"a\":\"x\\u0000\"}", ".a(some)"),
            ("v23Nil04Cons2i4s", "{\"Cons\":[1,\"x\\u0000\"]}", ".Cons.1"),
            ("&2LLm24heads4tail?^2LL", "{\"head\":\"ok\",\"tail\":{\"head\":\"o\\u0000k\",\"tail\":null}}", ".tail(some).head"),
            ("a?s", &nul, "[1](some)"),
        ] {
            let s = crate::schema::parse_schema(schema).unwrap();
            let ptr = crate::json::read_json_with_schema(json, &s).unwrap();
            let r = unsafe { first_null(ptr, &s) };
            let path = r.unwrap_or_else(|| panic!("{schema}: no NUL found"));
            assert!(path.starts_with(want), "{schema}: path={path}, want prefix {want}");
        }
        // And a clean value of each shape is clean.
        let s = crate::schema::parse_schema("&2LLm24heads4tail?^2LL").unwrap();
        let ptr = crate::json::read_json_with_schema("{\"head\":\"ok\",\"tail\":{\"head\":\"ok\",\"tail\":null}}", &s).unwrap();
        assert!(unsafe { first_null(ptr, &s) }.is_none());
    }

    /// The guard walks a chain far deeper than one frame per level could.
    #[test]
    fn nul_at_the_bottom_of_a_deep_chain() {
        crate::deep_tests::on_small_stack(|| {
            let _shm = setup();
            let s = crate::schema::parse_schema("&2LLm24heads4tail?^2LL").unwrap();
            let depth = crate::deep_tests::DEPTH;
            let mut text = String::new();
            for _ in 0..depth {
                text.push_str("{\"head\":\"ok\",\"tail\":");
            }
            text.push_str("{\"head\":\"x\\u0000\",\"tail\":null}");
            text.push_str(&"}".repeat(depth));
            let ptr = crate::json::read_json_with_schema(&text, &s).unwrap();
            let path = unsafe { first_null(ptr, &s) }.expect("NUL at the bottom");
            // The middle of the path is elided, so the slot's name and the
            // NUL's position fit any message buffer.
            assert!(path.len() < 400, "{}", path.len());
            assert!(path.starts_with(".tail(some).tail(some)"), "{path}");
            assert!(path.contains("(some)[..99984 segments..].tail(some)"), "{path}");
            assert!(path.ends_with(".tail(some).head (byte 1 of 2)"), "{path}");
            crate::shm::shfree(ptr).unwrap();
        });
    }

    unsafe fn visits_to_scan(json: &str, schema: &str) -> (Option<String>, usize) {
        let s = crate::schema::parse_schema(schema).unwrap();
        let ptr = crate::json::read_json_with_schema(json, &s).unwrap();
        VISITS.with(|v| v.set(0));
        let r = first_null(ptr, &s);
        let n = VISITS.with(|v| v.get());
        crate::shm::shfree(ptr).unwrap();
        (r, n)
    }

    /// A value whose type holds no String is not walked; a String-free
    /// field beside a String is skipped; a String inside nested types is
    /// still found.
    #[test]
    fn string_free_subtrees_are_not_walked() {
        let _shm = setup();
        let reals = format!("[{}]", vec!["1.5"; 100_000].join(","));
        let nul = "\\u0000";
        unsafe {
            assert_eq!(visits_to_scan(&reals, "af8"), (None, 0));
            let rec = format!("{{\"n\":3,\"xs\":{reals}}}");
            assert_eq!(visits_to_scan(&rec, "m21ni42xsaf8"), (None, 0));
            let recs = format!("[{}]", vec!["{\"n\":1,\"b\":[true,false]}"; 1000].join(","));
            assert_eq!(visits_to_scan(&recs, "am21ni41bab"), (None, 0));

            let mixed = format!("{{\"xs\":{reals},\"s\":\"a{nul}\"}}");
            let (r, n) = visits_to_scan(&mixed, "m22xsaf81ss");
            assert!(r.unwrap().starts_with(".s"));
            assert!(n < 10, "visits={n}");

            let deep = format!("[{{\"xs\":[1.0],\"t\":[[2,null],[3,\"b{nul}\"]]}}]");
            let (r, _) = visits_to_scan(&deep, "am22xsaf81tat2i4?s");
            let path = r.expect("NUL in a nested Str");
            assert!(path.starts_with("[0].t[1].1(some)"), "path={path}");

            let clean = "{\"Cons\":[1,{\"Cons\":[2,{\"Nil\":null}]}]}";
            let (r, n) = visits_to_scan(clean, "&2LLv23Nil04Cons2i4^2LL");
            assert_eq!((r, n), (None, 0));
        }
    }

    #[test]
    fn env_skip_default_off() {
        assert!(crate::test_support::exits_cleanly_in_a_forked_child(|| {
            crate::fork_policy::set_test_env(morloc_runtime_types::env::NULL_CHECK.name, None);
            !env_skip_null_check()
        }));
    }

    #[test]
    fn json_scan_clean_string() {
        assert_eq!(first_null_in_json_text(r#""hello""#).unwrap(), None);
    }

    // Helper: build the 6-byte JSON escape sequence for U+0000 without
    // putting a literal NUL byte in this source file. We assemble the
    // escape at runtime so the file stays plain ASCII.
    fn nul_escape() -> &'static str {
        "\\u0000"
    }

    #[test]
    fn json_scan_string_with_unicode_nul() {
        let json = format!("\"abc{}def\"", nul_escape());
        let r = first_null_in_json_text(&json).unwrap();
        assert!(r.is_some());
        let path = r.unwrap();
        assert!(path.contains("byte 3"), "path={}", path);
    }

    #[test]
    fn json_scan_nested_struct() {
        let json = format!(
            "{{\"a\":\"ok\",\"b\":[{{\"c\":\"ab{}c\"}}]}}",
            nul_escape()
        );
        let r = first_null_in_json_text(&json).unwrap();
        assert!(r.is_some());
        let path = r.unwrap();
        // Path should walk through .b[0].c
        assert!(path.contains(".b"), "path={}", path);
        assert!(path.contains("[0]"), "path={}", path);
        assert!(path.contains(".c"), "path={}", path);
    }

    #[test]
    fn json_scan_array_of_strings() {
        let json = format!(
            "[\"safe\",\"also safe\",\"x{}y\"]",
            nul_escape()
        );
        let r = first_null_in_json_text(&json).unwrap();
        assert!(r.is_some());
        assert!(r.unwrap().contains("[2]"));
    }

    #[test]
    fn json_scan_skips_non_string_leaves() {
        assert_eq!(first_null_in_json_text(r#"{"n":42,"f":3.14,"b":true}"#).unwrap(), None);
    }
}

mod c_abi {
    use super::*;

    /// The offset of the first byte of `len` bytes at `bytes` that is not
    /// valid UTF-8, or -1 when they are all valid or the check is off.
    #[no_mangle]
    pub unsafe extern "C" fn mlc_utf8_check(bytes: *const u8, len: usize) -> i64 {
        if bytes.is_null() || len == 0 {
            return -1;
        }
        let slice = std::slice::from_raw_parts(bytes, len);
        morloc_runtime_types::utf8::checked_first_invalid(slice).map_or(-1, |i| i as i64)
    }

    #[no_mangle]
    pub unsafe extern "C" fn morloc_first_null_in_value(voidstar: *const c_void, schema: *const CSchema, space: MorlocSpace) -> *mut c_char {
        super::morloc_first_null_in_value(voidstar, schema, space)
    }
}
