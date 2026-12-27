//! JSON <-> Voidstar conversion.

// A value crossing this module is user data: a narrowing or sign change
// goes through a checked conversion or a named helper, never `as`.
#![deny(clippy::cast_possible_wrap, clippy::cast_sign_loss, clippy::cast_possible_truncation)]

use crate::error::MorlocError;
use crate::schema::{Schema, SerialType, WriterSchema};
use crate::shm::{self, AbsPtr, Array, RelPtr, RELNULL};
use crate::walk::{self, Frame, Stack, Visit, Walker};
use crate::json_locate::{self, TextKind};
use serde_json::value::RawValue;
use std::io::{self, Write};
use std::str::FromStr;
use morloc_runtime_types::width::{self, out_of_range, IntSlot};
use morloc_runtime_types::json_text::{self, parse_nonfinite, write_json_string};
use morloc_runtime_types::shown;
use morloc_runtime_types::slots::{self, INT_SLOT_WIDTH, INT_WORD_OFFSET, VARIANT_PAYLOAD_OFFSET, VARIANT_SLOT_WIDTH};

/// Write handle to a region of shared memory.
///
/// # Safety invariant
/// `ptr` was obtained from `shmalloc` and points to at least `len` writable bytes.
struct ShmWriter {
    ptr: *mut u8,
    #[cfg(debug_assertions)]
    len: usize,
}

impl ShmWriter {
    /// # Safety
    /// `ptr` must point to `len` bytes of valid, writable SHM.
    unsafe fn new(ptr: *mut u8, len: usize) -> Self {
        let _ = len;
        ShmWriter { ptr, #[cfg(debug_assertions)] len }
    }

    fn as_ptr(&self) -> *mut u8 { self.ptr }

    fn write_bytes(&self, offset: usize, src: &[u8]) {
        debug_assert!(offset + src.len() <= { #[cfg(debug_assertions)] { self.len } #[cfg(not(debug_assertions))] { usize::MAX } });
        unsafe { std::ptr::copy_nonoverlapping(src.as_ptr(), self.ptr.add(offset), src.len()); }
    }

    fn zero(&self, offset: usize, count: usize) {
        unsafe { std::ptr::write_bytes(self.ptr.add(offset), 0, count); }
    }

    fn write_val<T: Copy>(&self, offset: usize, val: T) {
        unsafe { (self.ptr.add(offset) as *mut T).write_unaligned(val); }
    }

    fn write_array_header(&self, offset: usize, size: usize, data_rel: shm::RelPtr) {
        let arr = Array { size, data: data_rel };
        unsafe {
            std::ptr::copy_nonoverlapping(
                &arr as *const Array as *const u8, self.ptr.add(offset),
                std::mem::size_of::<Array>(),
            );
        }
    }

}

/// Read handle to SHM data.
///
/// # Safety invariant
/// `ptr` was obtained from `rel2abs`/`shmalloc` and points to valid readable SHM.
struct ShmReader { ptr: *const u8 }

impl ShmReader {
    /// # Safety
    /// `ptr` must point to valid, readable shared memory.
    unsafe fn new(ptr: *const u8) -> Self { ShmReader { ptr } }

    fn read_val<T: Copy>(&self, offset: usize) -> T {
        unsafe { (self.ptr.add(offset) as *const T).read_unaligned() }
    }
    fn read_u8(&self, offset: usize) -> u8 { self.read_val(offset) }
    fn read_array(&self, offset: usize) -> Array { unsafe { *(self.ptr.add(offset) as *const Array) } }

    /// A `Str` body as text; one that is not valid UTF-8 is an error
    /// (BASE-5), never read as empty.
    fn read_str(&self, offset: usize, len: usize) -> Result<&str, MorlocError> {
        let bytes = unsafe { std::slice::from_raw_parts(self.ptr.add(offset), len) };
        std::str::from_utf8(bytes).map_err(|e| {
            MorlocError::Serialization(format!(
                "a Str that is not valid UTF-8 (byte {} of {})",
                e.valid_up_to(),
                len
            ))
        })
    }

    /// Raw bytes with no UTF-8 validation, for `Vector U8` / `[U8]` bodies.
    fn read_bytes(&self, offset: usize, len: usize) -> &[u8] {
        unsafe { std::slice::from_raw_parts(self.ptr.add(offset), len) }
    }

    fn as_ptr(&self) -> *const u8 { self.ptr }
}

/// The constructors a bare (unquoted) token could name: every constructor
/// of an enum, the argument-free constructors of a variant (the others are
/// shapes, not words), looking through an optional. `None` for a type a
/// bare word can never name.
pub fn bare_ctor_names(schema: &Schema) -> Option<Vec<&str>> {
    match schema.serial_type {
        SerialType::Enum => Some(schema.keys.iter().map(|k| k.as_str()).collect()),
        // A symbol is never a bare word: its token is always the symbols.
        SerialType::Alphabet => None,
        SerialType::Variant => Some(
            schema
                .keys
                .iter()
                .zip(schema.parameters.iter())
                .filter(|(_, arm)| arm.size == 0)
                .map(|(k, _)| k.as_str())
                .collect(),
        ),
        SerialType::Optional => schema.parameters.first().and_then(bare_ctor_names),
        SerialType::Nil | SerialType::Bool | SerialType::Sint8 | SerialType::Sint16 | SerialType::Sint32 | SerialType::Sint64 | SerialType::Uint8 | SerialType::Uint16 | SerialType::Uint32 | SerialType::Uint64 | SerialType::Float32 | SerialType::Float64 | SerialType::String | SerialType::Array | SerialType::Tuple | SerialType::Map | SerialType::Int | SerialType::Table | SerialType::Recur | SerialType::IFile | SerialType::OStream | SerialType::IStream => None,
    }
}

/// The constructor a bare token names, matched without regard to case.
pub fn match_ctor_name<'a>(names: &[&'a str], token: &str) -> Option<&'a str> {
    let want = token.to_lowercase();
    names.iter().find(|k| k.to_lowercase() == want).copied()
}

/// True when a bare token names a constructor of this schema's type, which
/// is what lets the token bypass the source classifier: a bare word that
/// is a constructor is the value, not a file that failed to exist.
pub fn is_bare_ctor_token(schema: &Schema, token: &str) -> bool {
    bare_ctor_names(schema)
        .map(|names| match_ctor_name(&names, token.trim()).is_some())
        .unwrap_or(false)
}

pub fn read_json_with_schema(json_str: &str, schema: &Schema) -> Result<AbsPtr, MorlocError> {
    read_json_with_schema_dest(None, json_str, schema)
}

/// Read text the program generated; a rejection quotes none of it.
pub fn read_json_with_schema_dest(
    dest: Option<AbsPtr>, json_str: &str, schema: &Schema,
) -> Result<AbsPtr, MorlocError> {
    read_json_text(dest, json_str, schema, TextKind::Generated)
}

/// Read `json_str` as a value of `schema`, into `dest` or a fresh block.
/// A rejection is rendered against the text as `kind` allows (CLI-23).
pub fn read_json_text(
    dest: Option<AbsPtr>, json_str: &str, schema: &Schema, kind: TextKind,
) -> Result<AbsPtr, MorlocError> {
    read_json_located(dest, json_str, schema).map_err(|e| json_locate::render(json_str, schema, e, kind))
}

/// The leading JSON whitespace of `text`, in bytes.
fn leading_ws(text: &str) -> usize {
    text.bytes().take_while(|b| matches!(b, b' ' | b'\t' | b'\n' | b'\r')).count()
}

/// The byte offset in `text` of serde's line and column for `e`.
fn serde_offset(text: &str, e: &serde_json::Error) -> usize {
    if e.classify() == serde_json::error::Category::Eof {
        return text.len();
    }
    let line_start = if e.line() <= 1 {
        0
    } else {
        text.match_indices('\n').nth(e.line() - 2).map_or(text.len(), |(i, _)| i + 1)
    };
    let at = (line_start + e.column().saturating_sub(1)).min(text.len());
    // serde points at the last byte it read; a bare word is marked from
    // its start.
    let s = text.as_bytes();
    let word = |b: u8| b.is_ascii_alphanumeric() || b == b'_' || b >= 0x80;
    let mut i = at;
    while i > line_start && i <= s.len() && s.get(i).map_or(false, |&b| word(b)) && word(s[i - 1]) {
        i -= 1;
    }
    i
}

/// serde's message without its position.
fn serde_reason(e: &serde_json::Error) -> String {
    let m = e.to_string();
    match m.rfind(" at line ") {
        Some(i) => m[..i].to_string(),
        None => m,
    }
}

/// A syntax error in `text`: at a bare word where a value belongs, what
/// the schema expects there; otherwise serde's reason.
fn syntax_error(text: &str, schema: &Schema, e: &serde_json::Error) -> MorlocError {
    let at = serde_offset(text, e);
    let word = text[at..]
        .chars()
        .next()
        .map_or(false, |c| c.is_alphanumeric() || c == '_');
    if word && e.classify() == serde_json::error::Category::Syntax && serde_reason(e) != "trailing characters" {
        if let Some(node) = json_locate::node_at(text, at, schema) {
            return MorlocError::input_got(at, format!("expected {}", json_locate::describe(node)));
        }
    }
    if e.classify() == serde_json::error::Category::Eof {
        return MorlocError::input_at(at, format!("not valid JSON: {}", serde_reason(e)));
    }
    MorlocError::input_got(at, format!("not valid JSON: {}", serde_reason(e)))
}

/// Read `json_str`; an input error holds an offset into `json_str`.
fn read_json_located(
    dest: Option<AbsPtr>, json_str: &str, schema: &Schema,
) -> Result<AbsPtr, MorlocError> {
    // RawValue keeps each leaf's text, so an Int beyond i64/u64 is not read as f64.
    let rv: Box<RawValue> = match serde_json::from_str(json_str) {
        Ok(v) => v,
        Err(e) => {
            // A bare constructor name is the natural way to spell an enum on
            // the command line (`cmd G`), but it is not valid JSON on its
            // own. Quoting it on the retry is unambiguous BECAUSE the first
            // attempt already succeeded for every JSON literal: `null`,
            // numbers and quoted strings all parse, so only a bare word
            // reaches here.
            let base = leading_ws(json_str);
            let token = json_str.trim();
            let word_shaped = !token.is_empty()
                && token.chars().all(|c| c.is_alphanumeric() || c == '_');
            if let Some(names) = bare_ctor_names(schema).filter(|_| word_shaped) {
                let name = match_ctor_name(&names, token).ok_or_else(|| {
                    MorlocError::input_got(base, format!("expected one of {}", names.join(", ")))
                })?;
                let quoted = json_text::json_string(name);
                let rv: Box<RawValue> = serde_json::from_str(&quoted)
                    .map_err(|e2| MorlocError::Serialization(format!("JSON parse error: {}", e2)))?;
                let res = crate::recur::Resolver::new(schema);
                return load_value(&res, rv.get(), schema, dest).map_err(|e| match e {
                    MorlocError::InputAt(mut a) => {
                        a.offset = base;
                        MorlocError::InputAt(a)
                    }
                    e => e,
                });
            }
            return Err(syntax_error(json_str, schema, &e));
        }
    };
    let base = leading_ws(json_str);
    debug_assert!(json_str[base..].starts_with(rv.get()));
    let res = crate::recur::Resolver::new(schema);
    load_value(&res, rv.get(), schema, dest).map_err(|e| e.rebased(base))
}

/// Partial-record loader for the CLI dispatcher.
///
/// Given a JSON record source (object or array form), produce a vector
/// aligned to `schema.parameters` where each slot is either a freshly
/// allocated SHM voidstar holding that field's value, or `None` if the
/// source omitted the field. The schema must be a `Map`.
///
/// Object form may be partial: any key in the source must match a
/// field; missing keys yield `None`. Unknown keys raise an error so
/// typos surface clearly.
///
/// Array form must be complete: positional encoding has no notion of
/// "missing" and a shorter array is ambiguous between "drop the last
/// field" and "drop a middle one". Length mismatch is an error.
pub fn load_record_fields_from_json(
    json_str: &str,
    schema: &Schema,
) -> Result<Vec<Option<AbsPtr>>, MorlocError> {
    load_record_fields_located(json_str, schema)
        .map_err(|e| json_locate::render(json_str, schema, e, TextKind::Verbatim))
}

fn load_record_fields_located(
    json_str: &str,
    schema: &Schema,
) -> Result<Vec<Option<AbsPtr>>, MorlocError> {
    if !matches!(schema.serial_type, SerialType::Map) {
        return Err(err("load_record_fields_from_json requires a record (Map) schema"));
    }
    let rv: Box<RawValue> = serde_json::from_str(json_str).map_err(|e| syntax_error(json_str, schema, &e))?;
    let base = leading_ws(json_str);
    let text = rv.get();
    let n = schema.parameters.len();
    let mut out: Vec<Option<AbsPtr>> = vec![None; n];
    // Each field is walked on its own under the record's tree, so a field
    // of a recursive record still refers back to it.
    let res = crate::recur::Resolver::new(schema);
    let counts = count_containers(text.as_bytes());
    let mut lx = Lexer::new(text.as_bytes(), counts);
    let load_field = |lx: &mut Lexer, i: usize| -> Result<AbsPtr, MorlocError> {
        let fs = &schema.parameters[i];
        let abs = shm::shmalloc(fs.width)?;
        // SAFETY: abs is freshly allocated with fs.width bytes.
        unsafe { std::ptr::write_bytes(abs, 0, fs.width) };
        let mut w = LoadWalk::new(&res, lx);
        let mut st = Stack::new();
        st.enter(fs, abs, 0);
        walk::run(&mut w, &mut st)?;
        Ok(abs)
    };
    let fill = |lx: &mut Lexer, out: &mut Vec<Option<AbsPtr>>| -> Result<(), MorlocError> {
        match lx.peek() {
            Some(b'{') => {
                lx.pos += 1;
                lx.next_container += 1;
                let mut first = true;
                let mut unknown: Vec<(usize, String)> = Vec::new();
                loop {
                    lx.skip_ws();
                    if lx.peek() == Some(b'}') {
                        lx.pos += 1;
                        break;
                    }
                    if !first {
                        lx.expect(b',')?;
                    }
                    first = false;
                    let kpos = lx.pos_after_ws();
                    let key = lx.key()?;
                    let Some(i) = schema.keys.iter().position(|k| *k == key) else {
                        unknown.push((kpos, key));
                        lx.skip_value()?;
                        continue;
                    };
                    if out[i].is_some() {
                        return Err(MorlocError::input_at(kpos, format!("field {} is given twice", shown::quoted(&key))));
                    }
                    out[i] = Some(load_field(lx, i)?);
                }
                if let Some((at, _)) = unknown.first() {
                    let given: Vec<&str> = (0..n)
                        .filter(|&i| out[i].is_some())
                        .map(|i| schema.keys[i].as_str())
                        .chain(unknown.iter().map(|(_, k)| k.as_str()))
                        .collect();
                    let text = crate::record_names::problem(&given, &schema.keys, |_| true).unwrap_or_default();
                    return Err(MorlocError::input_at(*at, text));
                }
            }
            Some(b'[') => {
                let start = lx.pos;
                lx.pos += 1;
                let given = lx.counts[lx.next_container];
                lx.next_container += 1;
                if given != n {
                    return Err(MorlocError::input_got(
                        start,
                        format!(
                            "expected {} (as a list, exactly {} items in field order)",
                            json_locate::describe(schema),
                            n
                        ),
                    ));
                }
                for (i, slot) in out.iter_mut().enumerate() {
                    if i > 0 {
                        lx.expect(b',')?;
                    }
                    *slot = Some(load_field(lx, i)?);
                }
                lx.expect(b']')?;
            }
            _ => {
                return Err(MorlocError::input_got(lx.pos, format!("expected {}", json_locate::describe(schema))));
            }
        }
        Ok(())
    };
    fill(&mut lx, &mut out).map_err(|e| e.rebased(base))?;
    Ok(out)
}

const B64_READ: base64::engine::GeneralPurposeConfig = base64::engine::GeneralPurposeConfig::new()
    .with_decode_padding_mode(base64::engine::DecodePaddingMode::Indifferent)
    .with_decode_allow_trailing_bits(false);
const B64_STANDARD: base64::engine::GeneralPurpose =
    base64::engine::GeneralPurpose::new(&base64::alphabet::STANDARD, B64_READ);
const B64_URL_SAFE: base64::engine::GeneralPurpose =
    base64::engine::GeneralPurpose::new(&base64::alphabet::URL_SAFE, B64_READ);

/// Whether a byte list at this element type may be spelled as a base64
/// string (WIRE-12).
fn is_byte_element(es: &Schema) -> bool {
    es.serial_type == SerialType::Uint8
}

/// The symbols the JSON string `span` (quotes included) spells for the
/// alphabet `es` (WIRE-14): each character is the byte of its code point,
/// at most U+00FF, and must be a symbol.
fn decode_symbol_span(span: &str, es: &Schema) -> Result<Vec<u8>, MorlocError> {
    let inner = &span[1..span.len() - 1];
    let unescaped;
    let text = if inner.bytes().any(|b| b == b'\\' || b < 0x20) {
        unescaped = serde_json::from_str::<String>(span)
            .map_err(|e| err(&format!("bad string escape: {}", e)))?;
        unescaped.as_str()
    } else {
        inner
    };
    let bytes: Vec<u8> = if text.is_ascii() {
        text.as_bytes().to_vec()
    } else {
        text.chars()
            .map(|c| {
                u8::try_from(u32::from(c)).map_err(|_| {
                    err(&format!("the character U+{:04X} is above U+00FF, so it is no symbol", u32::from(c)))
                })
            })
            .collect::<Result<_, _>>()?
    };
    let set = es.alphabet_set();
    match bytes.iter().find(|&&b| !set.has(b)) {
        Some(&b) => Err(width::alphabet_symbol_error(b)),
        None => Ok(bytes),
    }
}

/// The bytes a JSON string spells at a sequence of `es`, or None when a
/// sequence of `es` is never a string.
fn string_sequence_bytes(span: &str, es: &Schema) -> Option<Result<Vec<u8>, MorlocError>> {
    if es.serial_type == SerialType::Alphabet {
        Some(decode_symbol_span(span, es))
    } else if is_byte_element(es) {
        Some(decode_base64_span(span))
    } else {
        None
    }
}

/// The string `span` read as a sequence of `es` under the array `schema`,
/// its length checked; a rejection is an input error at the string.
fn string_sequence_checked(span: &str, schema: &Schema, es: &Schema) -> Result<Vec<u8>, MorlocError> {
    let bytes = string_sequence_bytes(span, es)
        .unwrap_or_else(|| Err(MorlocError::Schema("not a string sequence".into())))
        .map_err(|e| detail_error(schema, e))?;
    schema.check_len(bytes.len()).map_err(|_| expected_error(schema))?;
    Ok(bytes)
}

/// The input error `expected <what schema reads>, got <token>`, at the
/// token the raising code is reading.
fn expected_error(schema: &Schema) -> MorlocError {
    MorlocError::input_got(0, format!("expected {}", json_locate::describe(schema)))
}

/// A rejection with a specific detail, `expected <what>, (<detail>), got
/// <token>`; internal failures pass unchanged.
fn detail_error(schema: &Schema, e: MorlocError) -> MorlocError {
    match e {
        MorlocError::Serialization(m) | MorlocError::Other(m) => {
            MorlocError::input_got(0, format!("expected {} ({})", json_locate::describe(schema), m))
        }
        e => e,
    }
}

/// A rejected leaf as an input error at its token; internal failures pass
/// unchanged.
fn leaf_error(schema: &Schema, e: MorlocError) -> MorlocError {
    match (schema.serial_type, e) {
        (SerialType::IFile | SerialType::OStream | SerialType::IStream, MorlocError::Other(m)) => {
            MorlocError::input_at(0, m)
        }
        (SerialType::Float32 | SerialType::Float64, MorlocError::Serialization(m)) if m.contains("out of range") => {
            let name = if schema.serial_type == SerialType::Float32 { "F32" } else { "F64" };
            MorlocError::input_got(0, format!("expected a number in the range of {}", name))
        }
        (SerialType::Alphabet, e @ MorlocError::Serialization(_)) => detail_error(schema, e),
        (_, MorlocError::Serialization(_) | MorlocError::Other(_)) => expected_error(schema),
        (_, e) => e,
    }
}

/// The bytes the JSON string `span` (quotes included) spells in base64
/// (WIRE-12): either alphabet, padded or not, after JSON escapes.
fn decode_base64_span(span: &str) -> Result<Vec<u8>, MorlocError> {
    use base64::Engine;
    let inner = &span[1..span.len() - 1];
    let unescaped;
    let text = if inner.contains('\\') {
        unescaped = serde_json::from_str::<String>(span)
            .map_err(|e| err(&format!("bad string escape: {}", e)))?;
        unescaped.as_str()
    } else {
        inner
    };
    let engine = if text.bytes().any(|b| b == b'-' || b == b'_') { &B64_URL_SAFE } else { &B64_STANDARD };
    if text.ends_with('=') && text.len() % 4 != 0 {
        return Err(err("its base64 padding is incomplete"));
    }
    engine.decode(text).map_err(|e| err(&format!("not base64: {}", e)))
}

fn alloc(dest: Option<AbsPtr>, size: usize) -> Result<ShmWriter, MorlocError> {
    let ptr = match dest { Some(p) => p, None => shm::shmalloc(size)? };
    // SAFETY: ptr from shmalloc or caller-provided valid SHM of sufficient size
    Ok(unsafe { ShmWriter::new(ptr, size) })
}

/// Load `text`, a JSON value already checked to be well formed, under
/// `schema` (a node of the tree `res` indexes), into `dest` or a fresh
/// block.
fn load_value(
    res: &crate::recur::Resolver<'_>,
    text: &str,
    schema: &Schema,
    dest: Option<AbsPtr>,
) -> Result<AbsPtr, MorlocError> {
    let counts = count_containers(text.as_bytes());
    let mut lx = Lexer::new(text.as_bytes(), counts);
    let schema = res.resolve(schema)?;
    // A root leaf, and a root string or array, get one block holding the
    // slot and its data together; every nested value writes into a slot
    // its parent laid out.
    let root = match (schema.serial_type, dest) {
        (SerialType::Array, None) => {
            lx.skip_ws();
            let es = schema.parameters.first().ok_or_else(|| err("array has no element type"))?;
            if lx.peek() == Some(b'"') && (is_byte_element(es) || es.serial_type == SerialType::Alphabet) {
                let span = lx.value_span()?;
                let bytes = string_sequence_checked(span, schema, es)?;
                let hdr = std::mem::size_of::<Array>();
                let w = alloc(None, hdr + bytes.len())?;
                let data_rel = if bytes.is_empty() {
                    RELNULL
                } else {
                    // SAFETY: the block holds the header and then the bytes.
                    shm::abs2rel(unsafe { w.as_ptr().add(hdr) })?
                };
                w.write_array_header(0, bytes.len(), data_rel);
                w.write_bytes(hdr, &bytes);
                return Ok(w.as_ptr());
            }
            if lx.peek() != Some(b'[') || es.serial_type == SerialType::Alphabet {
                return Err(expected_error(schema));
            }
            let n = lx.counts[lx.next_container];
            let hdr = std::mem::size_of::<Array>();
            let w = alloc(None, hdr + n * es.width)?;
            w.zero(0, hdr + n * es.width);
            w.as_ptr()
        }
        (SerialType::Tuple | SerialType::Map | SerialType::Optional | SerialType::Variant, _) => {
            let w = alloc(dest, schema.width)?;
            w.zero(0, schema.width);
            w.as_ptr()
        }
        (SerialType::Array, Some(d)) => d,
        _ => {
            let span = lx.value_span()?;
            let mut parts: Vec<AbsPtr> = Vec::new();
            let leaf = match write_leaf(span, schema, dest, &mut parts) {
                Ok(p) => p,
                Err(e) => {
                    for p in parts {
                        let _ = shm::shfree(p);
                    }
                    return Err(leaf_error(schema, e));
                }
            };
            if parts.is_empty() || dest.is_some() {
                return Ok(leaf);
            }
            // SAFETY: `parts` is every block the leaf took below `leaf`,
            // which is laid out as `schema` describes.
            return unsafe { crate::voidstar::consolidate(leaf, schema, &parts) };
        }
    };
    let mut w = LoadWalk::new(res, &mut lx);
    let mut st = Stack::new();
    let single_block = dest.is_none() && schema.serial_type == SerialType::Array;
    st.enter(schema, root, if single_block { 1 } else { 0 });
    if let Err(e) = walk::run(&mut w, &mut st) {
        for p in w.parts.drain(..) {
            let _ = shm::shfree(p);
        }
        if dest.is_none() {
            let _ = shm::shfree(root);
        }
        return Err(e);
    }
    if w.parts.is_empty() || dest.is_some() {
        return Ok(root);
    }
    let parts = std::mem::take(&mut w.parts);
    // SAFETY: `parts` is every block the walk took below `root`, `root`
    // is laid out as `schema` describes, and nothing else points into them.
    unsafe { crate::voidstar::consolidate(root, schema, &parts) }
}

/// The element or member count of every `[` and `{` in `text`, in text
/// order, so a container can be sized before its children are read.
fn count_containers(text: &[u8]) -> Vec<usize> {
    let mut counts: Vec<usize> = Vec::new();
    // Index into `counts` of each open container, innermost last, with
    // whether it has seen a value yet.
    let mut open: Vec<(usize, bool)> = Vec::new();
    let mut i = 0;
    while i < text.len() {
        match text[i] {
            b'"' => {
                if let Some(top) = open.last_mut() {
                    top.1 = true;
                }
                i += 1;
                while i < text.len() && text[i] != b'"' {
                    if text[i] == b'\\' {
                        i += 1;
                    }
                    i += 1;
                }
            }
            b'[' | b'{' => {
                if let Some(top) = open.last_mut() {
                    top.1 = true;
                }
                open.push((counts.len(), false));
                counts.push(0);
            }
            b']' | b'}' => {
                if let Some((idx, seen)) = open.pop() {
                    if seen {
                        counts[idx] += 1;
                    }
                }
            }
            b',' => {
                if let Some((idx, _)) = open.last() {
                    counts[*idx] += 1;
                }
            }
            b' ' | b'\t' | b'\n' | b'\r' => {}
            _ => {
                if let Some(top) = open.last_mut() {
                    top.1 = true;
                }
            }
        }
        i += 1;
    }
    counts
}

/// A cursor over well-formed JSON text. It finds token boundaries only.
struct Lexer<'t> {
    s: &'t [u8],
    pos: usize,
    counts: Vec<usize>,
    /// The next entry of `counts`: containers are entered in text order.
    next_container: usize,
}

impl<'t> Lexer<'t> {
    fn new(s: &'t [u8], counts: Vec<usize>) -> Lexer<'t> {
        Lexer { s, pos: 0, counts, next_container: 0 }
    }

    fn skip_ws(&mut self) {
        while self.pos < self.s.len() && matches!(self.s[self.pos], b' ' | b'\t' | b'\n' | b'\r') {
            self.pos += 1;
        }
    }

    fn peek(&mut self) -> Option<u8> {
        self.skip_ws();
        self.s.get(self.pos).copied()
    }

    fn expect(&mut self, c: u8) -> Result<(), MorlocError> {
        if self.peek() == Some(c) {
            self.pos += 1;
            Ok(())
        } else {
            Err(err(&format!("expected '{}' at byte {} of the JSON value", c as char, self.pos)))
        }
    }

    /// The text of the next value: a string up to its closing quote, a
    /// number or literal up to its delimiter, or a whole container.
    fn value_span(&mut self) -> Result<&'t str, MorlocError> {
        let start = self.pos_after_ws();
        let end = self.skip_value()?;
        Ok(std::str::from_utf8(&self.s[start..end]).expect("JSON text is UTF-8"))
    }

    fn pos_after_ws(&mut self) -> usize {
        self.skip_ws();
        self.pos
    }

    /// Advance past the next value, returning where it ended. Containers
    /// passed over are accounted for in `next_container`.
    fn skip_value(&mut self) -> Result<usize, MorlocError> {
        self.skip_ws();
        let s = self.s;
        let mut i = self.pos;
        match s.get(i) {
            Some(b'"') => {
                i += 1;
                while i < s.len() && s[i] != b'"' {
                    if s[i] == b'\\' {
                        i += 1;
                    }
                    i += 1;
                }
                i += 1;
            }
            Some(b'[') | Some(b'{') => {
                let mut depth = 0usize;
                while i < s.len() {
                    match s[i] {
                        b'"' => {
                            i += 1;
                            while i < s.len() && s[i] != b'"' {
                                if s[i] == b'\\' {
                                    i += 1;
                                }
                                i += 1;
                            }
                        }
                        b'[' | b'{' => {
                            depth += 1;
                            self.next_container += 1;
                        }
                        b']' | b'}' => {
                            depth -= 1;
                            if depth == 0 {
                                i += 1;
                                break;
                            }
                        }
                        _ => {}
                    }
                    i += 1;
                }
            }
            Some(_) => {
                while i < s.len() && !matches!(s[i], b',' | b']' | b'}' | b' ' | b'\t' | b'\n' | b'\r') {
                    i += 1;
                }
            }
            None => return Err(err("unexpected end of JSON value")),
        }
        self.pos = i;
        Ok(i)
    }

    /// An object member's key, decoded, with its colon consumed.
    fn key(&mut self) -> Result<String, MorlocError> {
        if self.peek() != Some(b'"') {
            return Err(err(&format!("expected an object key at byte {} of the JSON value", self.pos)));
        }
        let span = self.value_span()?;
        let key: String = serde_json::from_str(span).map_err(|e| err(&format!("bad object key: {e}")))?;
        self.expect(b':')?;
        Ok(key)
    }

    /// Enter the container at the cursor, returning its element count.
    fn open(&mut self, c: u8) -> Result<usize, MorlocError> {
        self.expect(c)?;
        let n = self.counts[self.next_container];
        self.next_container += 1;
        Ok(n)
    }
}

/// Decode a leaf from its token text into `dest` (or a fresh block).
fn write_leaf(
    text: &str,
    schema: &Schema,
    dest: Option<AbsPtr>,
    parts: &mut Vec<AbsPtr>,
) -> Result<AbsPtr, MorlocError> {
    match schema.serial_type {
        SerialType::Nil => {
            if !is_null(text) { return Err(err(&format!("expected null, got {}", found(text)))); }
            Ok(alloc(dest, 0)?.as_ptr())
        }
        SerialType::Bool => {
            let t = text.trim();
            let b = match t {
                "true" => 1u8, "false" => 0u8,
                _ => return Err(err(&format!("expected bool, got {}", found(t)))),
            };
            let w = alloc(dest, 1)?; w.write_val::<u8>(0, b); Ok(w.as_ptr())
        }
        SerialType::Sint8  => { let w = alloc(dest, 1)?; w.write_val::<i8>(0,  parse_int::<i8>(text)?);  Ok(w.as_ptr()) }
        SerialType::Sint16 => { let w = alloc(dest, 2)?; w.write_val::<i16>(0, parse_int::<i16>(text)?); Ok(w.as_ptr()) }
        SerialType::Sint32 => { let w = alloc(dest, 4)?; w.write_val::<i32>(0, parse_int::<i32>(text)?); Ok(w.as_ptr()) }
        SerialType::Sint64 => { let w = alloc(dest, 8)?; w.write_val::<i64>(0, parse_int::<i64>(text)?); Ok(w.as_ptr()) }
        SerialType::Uint8  => { let w = alloc(dest, 1)?; w.write_val::<u8>(0,  parse_int::<u8>(text)?);  Ok(w.as_ptr()) }
        // An enum reads as its constructor name; a rejection lists the declared
        // names.
        SerialType::Enum => {
            let t = text.trim();
            let name: String = if t.starts_with('"') {
                serde_json::from_str(t).map_err(|e| err(&format!("bad string: {}", e)))?
            } else {
                return Err(err(&format!(
                    "expected one of {}, got {}",
                    schema.keys.join(", "),
                    found(t)
                )));
            };
            let tag = schema.keys.iter().position(|k| *k == name).ok_or_else(|| {
                err(&format!(
                    "{} is not a constructor of this type; expected one of {}",
                    shown::quoted(&name),
                    schema.keys.join(", ")
                ))
            })?;
            let w = alloc(dest, 1)?;
            w.write_val::<u8>(0, width::arm_tag(tag, schema.size).ok_or_else(|| MorlocError::Schema("enum tag out of range".into()))?);
            Ok(w.as_ptr())
        }
        // A symbol reads as a one-character string (WIRE-14).
        SerialType::Alphabet => {
            let t = text.trim();
            if !(t.len() >= 2 && t.starts_with('"') && t.ends_with('"')) {
                return Err(err(&format!("expected a one-character string, got {}", found(t))));
            }
            match decode_symbol_span(t, schema)?[..] {
                [b] => { let w = alloc(dest, 1)?; w.write_val::<u8>(0, b); Ok(w.as_ptr()) }
                _ => Err(err(&format!("expected one alphabet symbol, got {}", found(t)))),
            }
        }
        SerialType::Uint16 => { let w = alloc(dest, 2)?; w.write_val::<u16>(0, parse_int::<u16>(text)?); Ok(w.as_ptr()) }
        SerialType::Uint32 => { let w = alloc(dest, 4)?; w.write_val::<u32>(0, parse_int::<u32>(text)?); Ok(w.as_ptr()) }
        SerialType::Uint64 => { let w = alloc(dest, 8)?; w.write_val::<u64>(0, parse_int::<u64>(text)?); Ok(w.as_ptr()) }
        SerialType::Float32 => {
            let f = parse_f32(text)?;
            let w = alloc(dest, 4)?; w.write_val::<f32>(0, f); Ok(w.as_ptr())
        }
        SerialType::Float64 => { let w = alloc(dest, 8)?; w.write_val::<f64>(0, parse_float(text, "F64")?);        Ok(w.as_ptr()) }

        SerialType::Int => {
            let digits = extract_bigint_digits(text)?;
            let limbs = crate::eval_ffi::decimal_to_limbs(digits)?;
            let nlimbs = limbs.len();
            if let Some([size, value]) = slots::inline_bigint(&limbs) {
                let w = alloc(dest, INT_SLOT_WIDTH)?;
                w.write_val::<i64>(0, size);
                w.write_val::<i64>(INT_WORD_OFFSET, value);
                return Ok(w.as_ptr());
            }
            let limb_bytes = nlimbs * 8;
            // SAFETY: `limbs` owns `nlimbs` u64s, so this is its byte view.
            let limb_src = unsafe {
                std::slice::from_raw_parts(limbs.as_ptr() as *const u8, limb_bytes)
            };
            if dest.is_some() {
                let w = alloc(dest, INT_SLOT_WIDTH)?;
                // SAFETY: limb_src is a live slice of limb_bytes bytes.
                let abs = unsafe { shm::shmemcpy(limb_src.as_ptr(), limb_bytes) }?;
                parts.push(abs);
                w.write_val::<usize>(0, nlimbs);
                w.write_val::<shm::RelPtr>(INT_WORD_OFFSET, shm::abs2rel(abs)?);
                Ok(w.as_ptr())
            } else {
                // A root Int carries its limbs in its own block, just past the
                // slot, so they stay 8-aligned.
                let w = alloc(None, INT_SLOT_WIDTH + limb_bytes)?;
                w.write_bytes(INT_SLOT_WIDTH, limb_src);
                // SAFETY: the limbs are just past the slot in the same shmalloc block
                let data_rel = shm::abs2rel(unsafe { w.as_ptr().add(INT_SLOT_WIDTH) })?;
                w.write_val::<usize>(0, nlimbs);
                w.write_val::<shm::RelPtr>(INT_WORD_OFFSET, data_rel);
                Ok(w.as_ptr())
            }
        }

        SerialType::String => {
            let s: String = serde_json::from_str(text)
                .map_err(|e| err(&format!("expected string: {}", e)))?;
            let bytes = s.as_bytes();
            let hdr = std::mem::size_of::<Array>();

            let (w, data_rel) = if dest.is_some() {
                let w = alloc(dest, hdr)?;
                let data_rel = if bytes.is_empty() { RELNULL } else {
                    // SAFETY: bytes is a live slice.
                    let abs = unsafe { shm::shmemcpy(bytes.as_ptr(), bytes.len()) }?;
                    parts.push(abs);
                    shm::abs2rel(abs)?
                };
                (w, data_rel)
            } else {
                let w = alloc(None, hdr + bytes.len())?;
                w.write_bytes(hdr, bytes);
                // SAFETY: data is hdr bytes into the same shmalloc block
                let data_rel = shm::abs2rel(unsafe { w.as_ptr().add(hdr) })?;
                (w, data_rel)
            };
            w.write_array_header(0, bytes.len(), data_rel);
            Ok(w.as_ptr())
        }

        SerialType::IFile | SerialType::OStream | SerialType::IStream => {
            // The JSON value is the file path, stored as a TAG_PATH stream-handle field.
            use morloc_runtime_types::stream_handle as sh;
            let s: String = serde_json::from_str(text)
                .map_err(|e| err(&format!("expected string: {}", e)))?;
            if crate::stream::served_stdio_path(&s) {
                return Err(crate::stream::served_stdio_error(&s));
            }
            let bytes = s.as_bytes();

            let (w, payload) = if dest.is_some() {
                let w = alloc(dest, sh::STREAM_HANDLE_FIELD_SIZE)?;
                let payload = if bytes.is_empty() {
                    sh::RELNULL_PAYLOAD
                } else {
                    let block = shm::shmalloc(sh::path_suballoc_size(bytes.len()))?;
                    parts.push(block);
                    unsafe { sh::write_path_suballoc(block, bytes); }
                    sh::path_payload(shm::abs2rel(block)?)
                };
                (w, payload)
            } else {
                let suballoc = sh::path_suballoc_size(bytes.len());
                let w = alloc(None, sh::STREAM_HANDLE_FIELD_SIZE + suballoc)?;
                let payload = if bytes.is_empty() {
                    sh::RELNULL_PAYLOAD
                } else {
                    let body_ptr = unsafe {
                        w.as_ptr().add(sh::STREAM_HANDLE_FIELD_SIZE)
                    };
                    unsafe { sh::write_path_suballoc(body_ptr, bytes); }
                    sh::path_payload(shm::abs2rel(body_ptr)?)
                };
                (w, payload)
            };
            unsafe { sh::write_field(w.as_ptr(), sh::TAG_PATH, payload); }
            Ok(w.as_ptr())
        }

        other @ (SerialType::Array | SerialType::Tuple | SerialType::Map | SerialType::Optional | SerialType::Table | SerialType::Recur | SerialType::Variant) => Err(MorlocError::Schema(format!("{other:?} is not a leaf type"))),
    }
}

/// The JSON loader. A frame's `data` is the slot the node is written into;
/// `x` is 1 for a root array laid out as one block with its data, and a
/// record's seen-set id or array-form marker once the record is open.
/// Object members are read in the order the text gives them, and a
/// deferred child consumes its own text before the parent resumes, so the
/// cursor position is all the continuation needs.
struct LoadWalk<'a, 'r, 't> {
    res: &'a crate::recur::Resolver<'r>,
    lx: &'a mut Lexer<'t>,
    /// The fields each open object-form record has seen, one bit per
    /// field; a frame's `x` names its set. Sets are reused once a record
    /// closes.
    seen: Vec<Vec<u64>>,
    /// The keys each open object-form record skipped as not its fields,
    /// under the same id as its seen set.
    /// Per seen set, the keys that are no field, and where each stands.
    unknown: Vec<Vec<(usize, String)>>,
    free: Vec<usize>,
    /// Every block taken for a part of the value below its root. The
    /// loader cannot size its result before parsing it, so it builds the
    /// value as a graph and `consolidate` copies it into the one block a
    /// pool can release; this is the list that copy gives back.
    parts: Vec<AbsPtr>,
}

impl<'a, 'r, 't> LoadWalk<'a, 'r, 't> {
    fn new(res: &'a crate::recur::Resolver<'r>, lx: &'a mut Lexer<'t>) -> Self {
        LoadWalk { res, lx, seen: Vec::new(), unknown: Vec::new(), free: Vec::new(), parts: Vec::new() }
    }

    /// Why the keys read into set `id` cannot name the fields of `schema`.
    fn names_problem(&self, schema: &'r Schema, id: usize) -> String {
        let seen = |i: usize| self.seen[id][i / 64] & (1u64 << (i % 64)) != 0;
        let optional = |i: usize| self.res.resolve(&schema.parameters[i]).is_ok_and(|p| p.serial_type == SerialType::Optional);
        let given: Vec<&str> = (0..schema.keys.len())
            .filter(|&i| seen(i))
            .map(|i| schema.keys[i].as_str())
            .chain(self.unknown[id].iter().map(|(_, k)| k.as_str()))
            .collect();
        crate::record_names::problem(&given, &schema.keys, optional).unwrap_or_default()
    }

    /// A cleared set for a record of `n` fields.
    fn seen_set(&mut self, n: usize) -> usize {
        let words = (n + 63) / 64;
        match self.free.pop() {
            Some(id) => {
                self.seen[id].clear();
                self.seen[id].resize(words, 0);
                self.unknown[id].clear();
                id
            }
            None => {
                self.seen.push(vec![0u64; words]);
                self.unknown.push(Vec::new());
                self.seen.len() - 1
            }
        }
    }

    /// Read the next value into `slot` under `s`: a leaf in place, a
    /// container in place when nothing below it can recurse, else on the
    /// stack beneath the parent's continuation.
    fn child(
        &mut self,
        st: &mut Stack<u64>,
        f: &Frame<u64>,
        idx: usize,
        s: &'r Schema,
        slot: AbsPtr,
    ) -> Result<Visit, MorlocError> {
        if self.res.flat(s) {
            self.step(st, Frame::new(s, slot, 0))?;
            Ok(Visit::Done)
        } else {
            walk::defer(self, st, f, idx, s, slot, 0);
            Ok(Visit::Deferred)
        }
    }

    /// Where an array's data region lives: right after the header for a
    /// root array laid out as one block, else in the block the header
    /// points at (allocated on the first visit).
    fn array_data(&mut self, f: &Frame<u64>, n: usize, ew: usize) -> Result<*mut u8, MorlocError> {
        let hdr = std::mem::size_of::<Array>();
        let hw = unsafe { ShmWriter::new(f.data as *mut u8, hdr) };
        if f.idx == 0 {
            let dp = if n == 0 {
                std::ptr::null_mut()
            } else if f.x == 1 {
                unsafe { (f.data as *mut u8).add(hdr) }
            } else {
                let dp = shm::shmalloc(n * ew)?;
                self.parts.push(dp);
                // SAFETY: freshly allocated with n * ew bytes.
                unsafe { std::ptr::write_bytes(dp, 0, n * ew) };
                dp
            };
            let data_rel = if dp.is_null() { RELNULL } else { shm::abs2rel(dp)? };
            hw.write_array_header(0, n, data_rel);
            return Ok(dp);
        }
        let arr = unsafe { *(f.data as *const Array) };
        Ok(shm::rel2abs(arr.data)?)
    }
}

impl<'a, 'r, 't> Walker<u64> for LoadWalk<'a, 'r, 't> {
    fn step(&mut self, st: &mut Stack<u64>, f: Frame<u64>) -> Result<(), MorlocError> {
        // SAFETY: frames hold nodes of the tree the resolver indexes, and
        // `data` is a slot of the node's width laid out by the parent.
        let schema: &'r Schema = self.res.resolve(unsafe { &*f.schema })?;
        let slot = f.data as *mut u8;
        // Where this value's text starts: a rejection of the value as a
        // whole is reported here. A resumed frame has read past it.
        let start = self.lx.pos_after_ws();
        match schema.serial_type {
            SerialType::Array => {
                let es = schema.parameters.first().ok_or_else(|| err("array has no element type"))?;
                let ew = es.width;
                if f.idx == 0 && self.lx.peek() == Some(b'"') && (is_byte_element(es) || es.serial_type == SerialType::Alphabet) {
                    let span = self.lx.value_span()?;
                    let bytes = string_sequence_checked(span, schema, es).map_err(|e| e.rebased(start))?;
                    let data = self.array_data(&f, bytes.len(), ew)?;
                    if !bytes.is_empty() {
                        // SAFETY: array_data gave a region of bytes.len() * ew bytes, and ew is 1.
                        unsafe { std::ptr::copy_nonoverlapping(bytes.as_ptr(), data, bytes.len()) };
                    }
                    return Ok(());
                }
                let n = if f.idx == 0 {
                    if self.lx.peek() != Some(b'[') || es.serial_type == SerialType::Alphabet {
                        return Err(expected_error(schema).rebased(start));
                    }
                    let n = self.lx.open(b'[')?;
                    schema.check_len(n).map_err(|_| expected_error(schema).rebased(start))?;
                    n
                } else {
                    unsafe { (*(f.data as *const Array)).size }
                };
                let data = self.array_data(&f, n, ew)?;
                let flat_elem = self.res.flat(es);
                for i in f.idx..n {
                    if i > 0 {
                        self.lx.expect(b',')?;
                    }
                    // SAFETY: data + i * ew is within the data allocation.
                    let ep = unsafe { data.add(i * ew) };
                    if flat_elem {
                        self.step(st, Frame::new(es, ep, 0))?;
                    } else if self.child(st, &f, i, es, ep)? == Visit::Deferred {
                        return Ok(());
                    }
                }
                self.lx.expect(b']')
            }
            SerialType::Tuple => {
                let n = schema.parameters.len();
                if f.idx == 0 {
                    if self.lx.peek() != Some(b'[') {
                        return Err(expected_error(schema).rebased(start));
                    }
                    let given = self.lx.open(b'[')?;
                    if given != n {
                        return Err(expected_error(schema).rebased(start));
                    }
                }
                for i in f.idx..n {
                    if i > 0 {
                        self.lx.expect(b',')?;
                    }
                    let sub = unsafe { slot.add(schema.offsets[i]) };
                    if self.child(st, &f, i, &schema.parameters[i], sub)? == Visit::Deferred {
                        return Ok(());
                    }
                }
                self.lx.expect(b']')
            }
            SerialType::Map => {
                // Records on the JSON wire accept two shapes:
                //
                //  - Object form `{"key": val, ...}`, in any member order.
                //    The keys name the record's fields (WIRE-17): an optional
                //    field left out is null, and a key that is no field or is
                //    given twice is an error.
                //
                //  - Array form `[v0, v1, ...]`, positional. Length must equal
                //    the field count exactly -- positional encoding has no
                //    notion of a missing key.
                //
                // The frame's `x` names the record's seen set in object form
                // and is `u64::MAX` in array form, where `idx` is the next
                // field; in object form `idx` counts members read.
                let n = schema.parameters.len();
                let mut x = f.x;
                if f.idx == 0 && x != u64::MAX {
                    match self.lx.peek() {
                        Some(b'{') => {
                            self.lx.open(b'{')?;
                            x = self.seen_set(n) as u64;
                        }
                        Some(b'[') => {
                            let given = self.lx.open(b'[')?;
                            if given != n {
                                return Err(MorlocError::input_got(
                                    start,
                                    format!(
                                        "expected {} (as a list, exactly {} items in field order)",
                                        json_locate::describe(schema),
                                        n
                                    ),
                                ));
                            }
                            x = u64::MAX;
                        }
                        _ => {
                            return Err(expected_error(schema).rebased(start));
                        }
                    }
                }
                let mut g = f;
                g.x = x;
                if x == u64::MAX {
                    for i in f.idx..n {
                        if i > 0 {
                            self.lx.expect(b',')?;
                        }
                        let sub = unsafe { slot.add(schema.offsets[i]) };
                        if self.child(st, &g, i, &schema.parameters[i], sub)? == Visit::Deferred {
                            return Ok(());
                        }
                    }
                    return self.lx.expect(b']');
                }
                let id = width::usize_from_u64(x);
                let mut members = f.idx;
                let close = loop {
                    if self.lx.peek() == Some(b'}') {
                        let close = self.lx.pos;
                        self.lx.pos += 1;
                        break close;
                    }
                    if members > 0 {
                        self.lx.expect(b',')?;
                    }
                    let kpos = self.lx.pos_after_ws();
                    let key = self.lx.key()?;
                    members += 1;
                    match schema.keys.iter().position(|k| *k == key) {
                        None => {
                            self.unknown[id].push((kpos, key));
                            self.lx.skip_value()?;
                        }
                        Some(i) => {
                            let (word, bit) = (i / 64, 1u64 << (i % 64));
                            if self.seen[id][word] & bit != 0 {
                                return Err(MorlocError::input_at(kpos, format!("field {} is given twice", shown::quoted(&key))));
                            }
                            self.seen[id][word] |= bit;
                            let sub = unsafe { slot.add(schema.offsets[i]) };
                            let fs = &schema.parameters[i];
                            if self.res.flat(fs) {
                                self.step(st, Frame::new(fs, sub, 0))?;
                            } else {
                                walk::defer(self, st, &g, members - 1, fs, sub, 0);
                                return Ok(());
                            }
                        }
                    }
                };
                let mut complete = self.unknown[id].is_empty();
                for (i, fs) in schema.parameters.iter().enumerate() {
                    if self.seen[id][i / 64] & (1u64 << (i % 64)) != 0 {
                        continue;
                    }
                    if self.res.resolve(fs)?.serial_type == SerialType::Optional {
                        let w = unsafe { ShmWriter::new(slot.add(schema.offsets[i]), std::mem::size_of::<RelPtr>()) };
                        w.write_val::<RelPtr>(0, RELNULL);
                    } else {
                        complete = false;
                    }
                }
                if !complete {
                    let at = self.unknown[id].first().map_or(close, |(pos, _)| *pos);
                    return Err(MorlocError::input_at(at, self.names_problem(schema, id)));
                }
                self.free.push(id);
                Ok(())
            }
            SerialType::Optional => {
                if f.idx > 0 {
                    return Ok(());
                }
                // The slot is a single relptr. Absent: RELNULL. Present: the
                // inner T in its own block, pointed at from the slot.
                let inner = schema.parameters.first().ok_or_else(|| err("optional has no inner type"))?;
                let w = unsafe { ShmWriter::new(slot, std::mem::size_of::<RelPtr>()) };
                if self.lx.peek() == Some(b'n') {
                    let span = self.lx.value_span()?;
                    if !is_null(span) {
                        return Err(expected_error(schema).rebased(start));
                    }
                    w.write_val::<RelPtr>(0, RELNULL);
                    return Ok(());
                }
                let inner_abs = shm::shmalloc(inner.width)?;
                self.parts.push(inner_abs);
                // SAFETY: inner_abs is freshly allocated with inner.width bytes.
                unsafe { std::ptr::write_bytes(inner_abs, 0, inner.width) };
                w.write_val::<RelPtr>(0, shm::abs2rel(inner_abs)?);
                self.child(st, &f, 0, inner, inner_abs)?;
                Ok(())
            }
            // A variant is externally tagged: `{"Circle": [1.0]}` for an arm
            // with fields, and the bare name `"Dot"` for one without. The
            SerialType::Variant => {
                if f.idx > 0 {
                    // The payload has been read; the object closes here.
                    if self.lx.peek() == Some(b',') {
                        return Err(MorlocError::input_at(
                            self.lx.pos,
                            "a variant object must have exactly one key, the constructor name",
                        ));
                    }
                    return self.lx.expect(b'}');
                }
                let w = unsafe { ShmWriter::new(slot, VARIANT_SLOT_WIDTH) };
                let (name, has_payload, name_at) = match self.lx.peek() {
                    Some(b'"') => {
                        let span = self.lx.value_span()?;
                        let name: String = serde_json::from_str(span).map_err(|_| expected_error(schema).rebased(start))?;
                        (name, false, start)
                    }
                    Some(b'{') => {
                        let members = self.lx.open(b'{')?;
                        if members != 1 {
                            return Err(MorlocError::input_got(
                                start,
                                format!(
                                    "expected {} (an object has exactly one key, the constructor name)",
                                    json_locate::describe(schema)
                                ),
                            ));
                        }
                        let at = self.lx.pos_after_ws();
                        (self.lx.key()?, true, at)
                    }
                    _ => {
                        return Err(expected_error(schema).rebased(start));
                    }
                };
                let tag = schema
                    .keys
                    .iter()
                    .position(|k| *k == name)
                    .ok_or_else(|| expected_error(schema).rebased(name_at))?;
                let arm = &schema.parameters[tag];
                w.write_val::<u8>(0, width::arm_tag(tag, schema.size).ok_or_else(|| MorlocError::Schema("variant tag out of range".into()))?);
                // The seven bytes between the tag and the payload pointer
                // are written explicitly so a variant's bytes are fully
                // determined by its value, rather than by whatever the
                // allocator last left there.
                for i in 1..VARIANT_PAYLOAD_OFFSET {
                    w.write_val::<u8>(i, 0);
                }
                if arm.size == 0 {
                    w.write_val::<RelPtr>(VARIANT_PAYLOAD_OFFSET, RELNULL);
                    if has_payload {
                        // A payload given to a constructor without fields is ignored.
                        self.lx.skip_value()?;
                        return self.lx.expect(b'}');
                    }
                    return Ok(());
                }
                if !has_payload {
                    return Err(MorlocError::input_at(
                        start,
                        format!("constructor '{name}' takes {} fields but was given none", arm.size),
                    ));
                }
                let payload = shm::shmalloc(arm.width)?;
                self.parts.push(payload);
                // SAFETY: freshly allocated with arm.width bytes.
                unsafe { std::ptr::write_bytes(payload, 0, arm.width) };
                w.write_val::<RelPtr>(VARIANT_PAYLOAD_OFFSET, shm::abs2rel(payload)?);
                if self.child(st, &f, 0, arm, payload)? == Visit::Done {
                    let mut g = f;
                    g.idx = 1;
                    return self.step(st, g);
                }
                Ok(())
            }
            SerialType::Table => {
                Err(err("Cannot load a Table from generic JSON; use the Arrow CSV/JSON reader path"))
            }
            SerialType::Recur => unreachable!("a back-reference resolves before it is stepped"),
            SerialType::Nil | SerialType::Bool | SerialType::Sint8 | SerialType::Sint16 | SerialType::Sint32 | SerialType::Sint64 | SerialType::Uint8 | SerialType::Uint16 | SerialType::Uint32 | SerialType::Uint64 | SerialType::Float32 | SerialType::Float64 | SerialType::String | SerialType::Int | SerialType::IFile | SerialType::OStream | SerialType::IStream | SerialType::Enum | SerialType::Alphabet => {
                let span = self.lx.value_span()?;
                write_leaf(span, schema, Some(slot), &mut self.parts).map_err(|e| leaf_error(schema, e).rebased(start))?;
                Ok(())
            }
        }
    }
}

/// 64 KiB, the default Linux pipe buffer.
const BUFWRITER_CAPACITY: usize = 64 * 1024;

/// `None` = flat, `Some(depth)` = pretty at that indent depth. Threaded
/// through the walker so containers know whether to emit newlines +
/// indentation; scalars ignore it.
type Pretty = Option<usize>;

/// The tree a JSON writer walks: the value's schema, giving every value its
/// default form, or a writer schema of it, giving the forms its `@encoding`
/// directives chose (WIRE-13).
#[derive(Clone, Copy)]
pub enum Form<'a> {
    Default(&'a Schema),
    Written(&'a WriterSchema),
}

impl<'a> Form<'a> {
    /// The writer schema `writer` of values of `schema`, or the default form
    /// when there is none.
    pub fn of(schema: &'a Schema, writer: Option<&'a WriterSchema>) -> Form<'a> {
        writer.map_or(Form::Default(schema), Form::Written)
    }

    fn tree(self) -> &'a Schema {
        match self {
            Form::Default(s) => s,
            Form::Written(w) => w.tree(),
        }
    }

    fn encoded(self) -> bool {
        matches!(self, Form::Written(_))
    }
}

/// The value as indented JSON.
#[cfg(test)]
pub(crate) fn pretty_json_string(ptr: AbsPtr, schema: &Schema) -> Result<String, MorlocError> {
    let mut buf: Vec<u8> = Vec::new();
    to_json(ptr, Form::Default(schema), &mut buf, Some(0))?;
    Ok(String::from_utf8(buf).expect("JSON output is UTF-8"))
}

/// Streaming JSON writer: emits into `w`, in the forms `form` gives,
/// without building the output.
pub fn write_json_as(ptr: AbsPtr, form: Form, w: &mut dyn Write) -> Result<(), MorlocError> {
    to_json(ptr, form, w, None)
}

/// The value as an owned JSON String.
pub fn voidstar_to_json_string(ptr: AbsPtr, schema: &Schema) -> Result<String, MorlocError> {
    voidstar_to_json_string_as(ptr, Form::Default(schema))
}

/// `voidstar_to_json_string` in the forms `form` gives.
pub fn voidstar_to_json_string_as(ptr: AbsPtr, form: Form) -> Result<String, MorlocError> {
    let mut buf: Vec<u8> = Vec::new();
    write_json_as(ptr, form, &mut buf)?;
    String::from_utf8(buf).map_err(|e| err(&format!("json utf8: {}", e)))
}

/// True when the top-level wire value is "null-ish": either Unit (Nil) or
/// an Optional whose relptr is RELNULL. Nested null inside a container
/// is not detected -- that would lose structural information.
///
/// # Safety
///
/// `ptr` must point to a live voidstar value of `schema`.
pub unsafe fn is_top_null(ptr: AbsPtr, schema: &Schema) -> bool {
    match schema.serial_type {
        SerialType::Nil => true,
        SerialType::Optional => {
            let r = unsafe { ShmReader::new(ptr) };
            r.read_val::<RelPtr>(0) == RELNULL
        }
        SerialType::Bool | SerialType::Sint8 | SerialType::Sint16 | SerialType::Sint32 | SerialType::Sint64 | SerialType::Uint8 | SerialType::Uint16 | SerialType::Uint32 | SerialType::Uint64 | SerialType::Float32 | SerialType::Float64 | SerialType::String | SerialType::Array | SerialType::Tuple | SerialType::Map | SerialType::Int | SerialType::Table | SerialType::Recur | SerialType::IFile | SerialType::OStream | SerialType::IStream | SerialType::Variant | SerialType::Enum | SerialType::Alphabet => false,
    }
}

/// The value as JSON on stdout, in the forms `form` gives.
///
/// # Safety
///
/// `ptr` must point to a live voidstar value of `form`'s schema.
pub unsafe fn print_voidstar_as(ptr: AbsPtr, form: Form, keep_null: bool) -> Result<(), MorlocError> {
    write_to_stdout(ptr, form, keep_null, None)
}

/// JSON-lines: one element per line. Streams element-by-element so
/// peak memory is one element's JSON body, not the whole list.
///
/// * `Array<T>` schema: iterate elements and emit each as JSON + `\n`.
/// * A byte list is one item (CLI-21), like a `Str`.
/// * Non-list schemas: emit the whole value on one line (equivalent
///   to `-f json` with a trailing newline). `-f jsonl` on a scalar
///   still parses as valid JSON-lines (one line, one value).
///
/// # Safety
///
/// `ptr` must point to a live voidstar value of `form`'s schema.
pub unsafe fn print_voidstar_jsonl_as(ptr: AbsPtr, form: Form) -> Result<(), MorlocError> {
    let mut w = io::BufWriter::with_capacity(BUFWRITER_CAPACITY, io::stdout().lock());
    unsafe { write_jsonl(ptr, form, &mut w) }?;
    map_io(w.flush())
}

/// # Safety
///
/// `ptr` must point to a live voidstar value of `form`'s schema.
unsafe fn write_jsonl(ptr: AbsPtr, form: Form, w: &mut dyn Write) -> Result<(), MorlocError> {
    let schema = form.tree();
    match schema.serial_type {
        SerialType::Array if !schema.is_one_item_sequence() => {
            let r = unsafe { ShmReader::new(ptr) };
            let arr = r.read_array(0);
            if arr.size == 0 || arr.data == RELNULL {
                return Ok(());
            }
            let es = &schema.parameters[0];
            let data = shm::rel2abs(arr.data)?;
            // Each element is walked under the whole schema, so a
            // back-reference inside an element still resolves.
            let res = crate::recur::Resolver::new(schema);
            for i in 0..arr.size {
                to_json_under(&res, unsafe { data.add(i * es.width) }, es, form.encoded(), w, None)?;
                map_io(w.write_all(b"\n"))?;
            }
            Ok(())
        }
        SerialType::Nil | SerialType::Bool | SerialType::Sint8 | SerialType::Sint16 | SerialType::Sint32 | SerialType::Sint64 | SerialType::Uint8 | SerialType::Uint16 | SerialType::Uint32 | SerialType::Uint64 | SerialType::Float32 | SerialType::Float64 | SerialType::String | SerialType::Array | SerialType::Tuple | SerialType::Map | SerialType::Optional | SerialType::Int | SerialType::Table | SerialType::Recur | SerialType::IFile | SerialType::OStream | SerialType::IStream | SerialType::Variant | SerialType::Enum | SerialType::Alphabet => {
            to_json(ptr, form, w, None)?;
            map_io(w.write_all(b"\n"))
        }
    }
}

/// Write the raw body of a `Str`, `Vector U8` or `[U8]` voidstar unchanged.
fn write_raw_body<W: io::Write>(r: &ShmReader, w: &mut W) -> Result<(), MorlocError> {
    let arr = r.read_array(0);
    if arr.size > 0 && arr.data != RELNULL {
        let dr = unsafe { ShmReader::new(shm::rel2abs(arr.data)?) };
        map_io(w.write_all(dr.read_bytes(0, arr.size)))?;
    }
    Ok(())
}

/// Write a raw value's content bytes to `w`. Supported shapes:
///   * `Str`         -- the body, unquoted (whole-list textual render)
///   * `[Str]`       -- concatenated bodies (streaming textual render)
///   * `Vector U8`   -- the raw bytes, also an alphabet sequence's symbols
///   * `[Vector U8]` -- concatenated byte blocks (streaming binary render)
///   * `[I8]`..`[U64]` -- the elements' bytes, little-endian, back to back
///   * `?T`          -- `T`'s bytes when present, nothing when absent
/// Any other shape is an error. `-f raw` takes what `Schema::is_raw_value`
/// admits (CLI-5); the lists of bodies are `@render` results. Does not flush:
/// the caller flushes (stdout) or owns the buffer (`Vec`).
fn write_voidstar_raw<W: io::Write>(
    w: &mut W,
    ptr: AbsPtr,
    schema: &Schema,
) -> Result<(), MorlocError> {
    if schema.serial_type == SerialType::Optional {
        let inner = schema.parameters.first().ok_or_else(|| err("optional has no inner type"))?;
        let rel = unsafe { ShmReader::new(ptr) }.read_val::<RelPtr>(0);
        if rel == RELNULL {
            return Ok(());
        }
        return write_voidstar_raw(w, shm::rel2abs(rel)?, inner);
    }
    if schema.is_fixed_int_list() {
        #[cfg(target_endian = "big")]
        compile_error!("CLI-5 writes fixed-width integers little-endian");
        let width = schema.parameters[0].width;
        let arr = unsafe { ShmReader::new(ptr) }.read_array(0);
        if arr.size > 0 && arr.data != RELNULL {
            let dr = unsafe { ShmReader::new(shm::rel2abs(arr.data)?) };
            map_io(w.write_all(dr.read_bytes(0, arr.size * width)))?;
        }
        return Ok(());
    }
    let shape = raw_shape(schema).ok_or_else(|| {
        err("raw output requires Str, [Str], Vector U8, [Vector U8], an alphabet \
             sequence or a list of them, or an optional of one of these")
    })?;
    let r = unsafe { ShmReader::new(ptr) };
    match shape {
        RawShape::Body | RawShape::Bytes => write_raw_body(&r, w),
        RawShape::Bodies => {
            let arr = r.read_array(0);
            if arr.size == 0 || arr.data == RELNULL {
                return Ok(());
            }
            let data = shm::rel2abs(arr.data)?;
            for i in 0..arr.size {
                let er = unsafe { ShmReader::new(data.add(i * std::mem::size_of::<Array>())) };
                write_raw_body(&er, w)?;
            }
            Ok(())
        }
    }
}

/// Write a streamed render's sub-packet, a list of handler results: each
/// element's `-f raw` bytes in order (CLI-8). A `[U8]` or `Vector U8`
/// sub-packet is its bytes.
fn write_voidstar_raw_batches<W: io::Write>(
    w: &mut W,
    ptr: AbsPtr,
    schema: &Schema,
) -> Result<(), MorlocError> {
    if raw_shape(schema) == Some(RawShape::Bytes) {
        return write_raw_body(unsafe { &ShmReader::new(ptr) }, w);
    }
    let elem = schema
        .parameters
        .first()
        .filter(|e| schema.serial_type == SerialType::Array && raw_shape(e).is_some())
        .ok_or_else(|| {
            err("a streamed render requires a handler returning Str, [Str], Vector U8, or [Vector U8]")
        })?;
    let arr = unsafe { ShmReader::new(ptr) }.read_array(0);
    if arr.size == 0 || arr.data == RELNULL {
        return Ok(());
    }
    let data = shm::rel2abs(arr.data)?;
    for i in 0..arr.size {
        write_voidstar_raw(w, unsafe { data.add(i * elem.width) }, elem)?;
    }
    Ok(())
}

/// The shapes `-f raw` writes.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum RawShape {
    /// `Str`: one body.
    Body,
    /// `[U8]`, `Vector U8` or an alphabet sequence: the array's bytes are
    /// the body.
    Bytes,
    /// `[Str]` / `[Vector U8]`: each element's body in turn.
    Bodies,
}

/// The raw shape of a value of `schema`, or `None` when raw output cannot
/// carry it.
pub(crate) fn raw_shape(schema: &Schema) -> Option<RawShape> {
    let is_bytes = |s: &Schema| s.is_one_item_sequence();
    if schema.serial_type == SerialType::String {
        return Some(RawShape::Body);
    }
    if is_bytes(schema) {
        return Some(RawShape::Bytes);
    }
    let elem = schema.parameters.first()?;
    (schema.serial_type == SerialType::Array && (elem.serial_type == SerialType::String || is_bytes(elem)))
        .then_some(RawShape::Bodies)
}

/// Verbatim `-f raw` output to stdout -- the output path for `render` terminal
/// handlers (which produce the final bytes).
pub fn print_voidstar_raw(ptr: AbsPtr, schema: &Schema) -> Result<(), MorlocError> {
    let mut w = io::BufWriter::with_capacity(BUFWRITER_CAPACITY, io::stdout().lock());
    write_voidstar_raw(&mut w, ptr, schema)?;
    map_io(w.flush())
}

/// A streamed render's sub-packet to stdout, as `write_voidstar_raw_batches`.
pub fn print_voidstar_raw_batches(ptr: AbsPtr, schema: &Schema) -> Result<(), MorlocError> {
    let mut w = io::BufWriter::with_capacity(BUFWRITER_CAPACITY, io::stdout().lock());
    write_voidstar_raw_batches(&mut w, ptr, schema)?;
    map_io(w.flush())
}

/// The same `-f raw` content bytes as an owned buffer -- for a media-typed
/// daemon HTTP response body (`Content-Type: <@mime>`).
pub fn voidstar_raw_to_bytes(ptr: AbsPtr, schema: &Schema) -> Result<Vec<u8>, MorlocError> {
    let mut buf: Vec<u8> = Vec::new();
    write_voidstar_raw(&mut buf, ptr, schema)?;
    Ok(buf)
}

/// # Safety
///
/// `ptr` must point to a live voidstar value of `form`'s schema.
pub unsafe fn pretty_print_voidstar_as(ptr: AbsPtr, form: Form, keep_null: bool) -> Result<(), MorlocError> {
    let schema = form.tree();
    // A top-level String prints as its unescaped body.
    if let SerialType::String = schema.serial_type {
        if !keep_null && is_top_null(ptr, schema) { return Ok(()); }
        let mut w = io::BufWriter::with_capacity(BUFWRITER_CAPACITY, io::stdout().lock());
        write_raw_body(unsafe { &ShmReader::new(ptr) }, &mut w)?;
        map_io(w.write_all(b"\n"))?;
        return map_io(w.flush());
    }
    write_to_stdout(ptr, form, keep_null, Some(0))
}

fn write_to_stdout(ptr: AbsPtr, form: Form, keep_null: bool, pretty: Pretty)
    -> Result<(), MorlocError>
{
    // SAFETY: forwarded from this function's own contract.
    if !keep_null && unsafe { is_top_null(ptr, form.tree()) } { return Ok(()); }
    let mut w = io::BufWriter::with_capacity(BUFWRITER_CAPACITY, io::stdout().lock());
    to_json(ptr, form, &mut w, pretty)?;
    map_io(w.write_all(b"\n"))?;
    map_io(w.flush())
}

/// Map a broken pipe to `PipeClosed` and any other io error to
/// `Serialization`.
#[inline]
fn map_io<T>(r: io::Result<T>) -> Result<T, MorlocError> {
    match r {
        Ok(v) => Ok(v),
        Err(e) if e.kind() == io::ErrorKind::BrokenPipe => Err(MorlocError::PipeClosed),
        Err(e) => Err(MorlocError::Serialization(e.to_string())),
    }
}

/// Write the value at `ptr` as JSON.
fn to_json(ptr: AbsPtr, form: Form, w: &mut dyn Write, pretty: Pretty) -> Result<(), MorlocError> {
    let schema = form.tree();
    let res = crate::recur::Resolver::new(schema);
    to_json_under(&res, ptr, schema, form.encoded(), w, pretty)
}

/// Write the value at `ptr`, whose schema is a node of the tree `res`
/// indexes (the root or any node beneath it).
fn to_json_under<'r>(
    res: &crate::recur::Resolver<'r>,
    ptr: AbsPtr,
    schema: &'r Schema,
    encoded: bool,
    w: &mut dyn Write,
    pretty: Pretty,
) -> Result<(), MorlocError> {
    let mut jw = JsonWalk { res, w, encoded };
    let mut st = Stack::new();
    st.enter(schema, ptr, pretty);
    walk::run(&mut jw, &mut st)
}

/// The JSON writer. A frame's `x` is the node's pretty-print depth
/// (`None` when printing flat). A container writes its opening bracket on
/// its first visit and its closing bracket as its post action, so a
/// deferred child's whole subtree lands between them.
struct JsonWalk<'a, 'r> {
    res: &'a crate::recur::Resolver<'r>,
    w: &'a mut dyn Write,
    /// The tree is a writer schema, whose hints choose forms (WIRE-13).
    encoded: bool,
}

impl<'a, 'r> JsonWalk<'a, 'r> {
    fn child(
        &mut self,
        st: &mut Stack<Pretty>,
        f: &Frame<Pretty>,
        idx: usize,
        s: &'r Schema,
        data: *const u8,
        pretty: Pretty,
    ) -> Result<Visit, MorlocError> {
        if self.res.flat(s) {
            self.step(st, Frame::new(s, data, pretty))?;
            Ok(Visit::Done)
        } else {
            walk::defer(self, st, f, idx, s, data, pretty);
            Ok(Visit::Deferred)
        }
    }

    /// Open a container, or write it whole when it is empty. Returns
    /// whether there is a body to write.
    fn open(&mut self, open: u8, close: u8, pretty: Pretty, empty: bool) -> Result<bool, MorlocError> {
        if empty {
            map_io(self.w.write_all(&[open, close]))?;
            return Ok(false);
        }
        match pretty {
            None => map_io(self.w.write_all(&[open]))?,
            Some(_) => map_io(self.w.write_all(&[open, b'\n']))?,
        }
        Ok(true)
    }

    fn close(&mut self, close: u8, pretty: Pretty) -> Result<(), MorlocError> {
        if let Some(depth) = pretty {
            map_io(self.w.write_all(b"\n"))?;
            write_indent(self.w, depth)?;
        }
        map_io(self.w.write_all(&[close]))
    }
}

/// Write alphabet symbols as one JSON string, each byte the code point of
/// the same number (WIRE-14).
fn write_symbols(w: &mut dyn Write, bytes: &[u8]) -> Result<(), MorlocError> {
    match std::str::from_utf8(bytes) {
        Ok(text) if text.is_ascii() => map_io(write_json_string(w, text)),
        _ => {
            let text: String = bytes.iter().map(|&b| char::from(b)).collect();
            map_io(write_json_string(w, &text))
        }
    }
}

/// Write `bytes` as a JSON string of padded standard base64 (WIRE-12).
fn write_base64(w: &mut dyn Write, bytes: &[u8]) -> Result<(), MorlocError> {
    use base64::Engine;
    const CHUNK: usize = 3 * 16 * 1024;
    let mut buf = [0u8; CHUNK / 3 * 4];
    map_io(w.write_all(b"\""))?;
    for chunk in bytes.chunks(CHUNK) {
        let n = base64::engine::general_purpose::STANDARD
            .encode_slice(chunk, &mut buf)
            .map_err(|e| err(&format!("base64: {e}")))?;
        map_io(w.write_all(&buf[..n]))?;
    }
    map_io(w.write_all(b"\""))
}

/// The depth children of a container at `pretty` print at.
fn child_pretty(pretty: Pretty) -> Pretty {
    pretty.map(|d| d + 1)
}

impl<'a, 'r> Walker<Pretty> for JsonWalk<'a, 'r> {
    fn has_finish(&self, f: &Frame<Pretty>) -> bool {
        // SAFETY: as in `step`.
        let s = match self.res.resolve(unsafe { &*f.schema }) {
            Ok(s) => s,
            Err(_) => return false,
        };
        let r = unsafe { ShmReader::new(f.data as *mut u8) };
        match s.serial_type {
            SerialType::Array if self.encoded && s.hint.as_deref() == Some("base64") => false,
            SerialType::Array if s.parameters.first().is_some_and(|e| e.serial_type == SerialType::Alphabet) => false,
            SerialType::Array => {
                let arr = r.read_array(0);
                !(arr.size == 0 || arr.data == RELNULL)
            }
            SerialType::Tuple | SerialType::Map => !s.parameters.is_empty(),
            SerialType::Variant => {
                let tag = r.read_u8(0) as usize;
                s.parameters.get(tag).map_or(false, |arm| arm.size != 0)
            }
            SerialType::Nil | SerialType::Bool | SerialType::Sint8 | SerialType::Sint16 | SerialType::Sint32 | SerialType::Sint64 | SerialType::Uint8 | SerialType::Uint16 | SerialType::Uint32 | SerialType::Uint64 | SerialType::Float32 | SerialType::Float64 | SerialType::String | SerialType::Optional | SerialType::Int | SerialType::Table | SerialType::Recur | SerialType::IFile | SerialType::OStream | SerialType::IStream | SerialType::Enum | SerialType::Alphabet => false,
        }
    }

    fn finish(&mut self, _st: &mut Stack<Pretty>, f: Frame<Pretty>) -> Result<(), MorlocError> {
        let s = self.res.resolve(unsafe { &*f.schema })?;
        match s.serial_type {
            SerialType::Array | SerialType::Tuple => self.close(b']', f.x),
            SerialType::Map => self.close(b'}', f.x),
            SerialType::Variant => map_io(self.w.write_all(b"}")),
            SerialType::Nil | SerialType::Bool | SerialType::Sint8 | SerialType::Sint16 | SerialType::Sint32 | SerialType::Sint64 | SerialType::Uint8 | SerialType::Uint16 | SerialType::Uint32 | SerialType::Uint64 | SerialType::Float32 | SerialType::Float64 | SerialType::String | SerialType::Optional | SerialType::Int | SerialType::Table | SerialType::Recur | SerialType::IFile | SerialType::OStream | SerialType::IStream | SerialType::Enum | SerialType::Alphabet => Ok(()),
        }
    }

    fn step(&mut self, st: &mut Stack<Pretty>, f: Frame<Pretty>) -> Result<(), MorlocError> {
        // SAFETY: frames hold nodes of the tree the resolver indexes, and
        // `data` points at a value laid out as that schema describes.
        let schema: &'r Schema = self.res.resolve(unsafe { &*f.schema })?;
        let r = unsafe { ShmReader::new(f.data as *mut u8) };
        let pretty = f.x;
        let w = &mut *self.w;
        match schema.serial_type {
            SerialType::Nil    => map_io(w.write_all(b"null"))?,
            SerialType::Bool   => map_io(w.write_all(
                if r.read_u8(0) != 0 { b"true" } else { b"false" }
            ))?,
            SerialType::Sint8  => map_io(write!(w, "{}", r.read_val::<i8>(0)))?,
            SerialType::Sint16 => map_io(write!(w, "{}", r.read_val::<i16>(0)))?,
            SerialType::Sint32 => map_io(write!(w, "{}", r.read_val::<i32>(0)))?,
            SerialType::Sint64 => map_io(write!(w, "{}", r.read_val::<i64>(0)))?,
            SerialType::Uint8  => map_io(write!(w, "{}", r.read_u8(0)))?,
            SerialType::Variant => {
                if f.idx > 0 {
                    return Ok(());
                }
                let tag = r.read_u8(0) as usize;
                let name = schema.keys.get(tag).ok_or_else(|| slots::variant_tag_error(tag, schema.size))?;
                let arm = &schema.parameters[tag];
                if arm.size == 0 {
                    map_io(write_json_string(w, name))?
                } else {
                    let payload = r.read_val::<RelPtr>(VARIANT_PAYLOAD_OFFSET);
                    map_io(w.write_all(b"{"))?;
                    map_io(write_json_string(w, name))?;
                    map_io(w.write_all(b":"))?;
                    if payload == RELNULL {
                        map_io(w.write_all(b"null"))?;
                    } else {
                        let inner = shm::rel2abs(payload)?;
                        if self.child(st, &f, 0, arm, inner, pretty)? == Visit::Deferred {
                            return Ok(());
                        }
                    }
                    return walk::end_step(self, st, &f);
                }
            }
            SerialType::Enum   => {
                let tag = r.read_u8(0) as usize;
                // A tag with no constructor means the value and the schema
                // disagree. Say so rather than inventing a name.
                let name = schema.keys.get(tag).ok_or_else(|| {
                    morloc_runtime_types::width::enum_tag_error(tag, &schema.keys)
                })?;
                map_io(write_json_string(w, name))?
            }
            SerialType::Alphabet => write_symbols(w, &[r.read_u8(0)])?,
            SerialType::Uint16 => map_io(write!(w, "{}", r.read_val::<u16>(0)))?,
            SerialType::Uint32 => map_io(write!(w, "{}", r.read_val::<u32>(0)))?,
            SerialType::Uint64 => map_io(write!(w, "{}", r.read_val::<u64>(0)))?,
            SerialType::Float32 => write_float(w, f64::from(r.read_val::<f32>(0)), true)?,
            SerialType::Float64 => write_float(w, r.read_val::<f64>(0), false)?,

            SerialType::Int => {
                let size = r.read_val::<usize>(0);
                if size == 0 {
                    map_io(w.write_all(b"0"))?;
                } else if size == 1 {
                    map_io(write!(w, "{}", r.read_val::<i64>(INT_WORD_OFFSET)))?;
                } else {
                    let relptr = r.read_val::<shm::RelPtr>(INT_WORD_OFFSET);
                    let bytes = unsafe { crate::voidstar::int_limb_bytes(size, relptr)? };
                    let limbs: Vec<u64> = bytes
                        .chunks_exact(8)
                        .map(|c| u64::from_ne_bytes(c.try_into().unwrap()))
                        .collect();
                    let s = crate::eval_ffi::limbs_to_decimal(&limbs);
                    map_io(w.write_all(s.as_bytes()))?;
                }
            }

            SerialType::String => {
                let arr = r.read_array(0);
                if arr.size == 0 || arr.data == RELNULL {
                    map_io(w.write_all(b"\"\""))?;
                } else {
                    let dr = unsafe { ShmReader::new(shm::rel2abs(arr.data)?) };
                    map_io(write_json_string(w, dr.read_str(0, arr.size)?))?;
                }
            }
            SerialType::IFile | SerialType::OStream | SerialType::IStream => {
                // A stream handle field is written as its file path.
                use morloc_runtime_types::stream_handle as sh;
                let field_ptr = r.as_ptr();
                let tag = unsafe { sh::read_tag(field_ptr) };
                let payload = unsafe { sh::read_payload(field_ptr) };
                if tag == sh::TAG_PATH {
                    // SAFETY: the value being written is live SHM.
                    let block = unsafe { crate::voidstar::path_suballoc(&crate::voidstar::Arena, payload) }?;
                    let bytes = block.map_or(&[][..], |b| &b[8..]);
                    let s = std::str::from_utf8(bytes).map_err(|_| {
                        MorlocError::Serialization("json stream-handle: path is not valid UTF-8".into())
                    })?;
                    map_io(write_json_string(w, s))?;
                } else if tag == sh::TAG_HANDLE {
                    let path = crate::stream::handle_path(sh::payload_handle(payload))?;
                    map_io(write_json_string(w, &path))?;
                } else {
                    return Err(MorlocError::Serialization(format!(
                        "json stream-handle: unsupported tag {}", tag,
                    )));
                }
            }
            SerialType::Array if schema.parameters.first().is_some_and(|e| e.serial_type == SerialType::Alphabet) => {
                let arr = r.read_array(0);
                let bytes: &[u8] = if arr.size == 0 || arr.data == RELNULL {
                    &[]
                } else {
                    // SAFETY: an alphabet sequence's body is `size` bytes in shared memory.
                    unsafe { std::slice::from_raw_parts(shm::rel2abs(arr.data)?, arr.size) }
                };
                write_symbols(w, bytes)?;
            }
            SerialType::Array if self.encoded && schema.hint.as_deref() == Some("base64") => {
                let arr = r.read_array(0);
                let bytes: &[u8] = if arr.size == 0 || arr.data == RELNULL {
                    &[]
                } else {
                    // SAFETY: a byte list's body is `size` bytes in shared memory.
                    unsafe { std::slice::from_raw_parts(shm::rel2abs(arr.data)?, arr.size) }
                };
                write_base64(w, bytes)?;
            }
            SerialType::Array => {
                let arr = r.read_array(0);
                let es = &schema.parameters[0];
                if f.idx == 0 {
                    let empty = arr.size == 0 || arr.data == RELNULL;
                    if !self.open(b'[', b']', pretty, empty)? {
                        return Ok(());
                    }
                }
                let data = shm::rel2abs(arr.data)?;
                let cp = child_pretty(pretty);
                let flat_elem = self.res.flat(es);
                for i in f.idx..arr.size {
                    write_sep(self.w, i, pretty)?;
                    let p = unsafe { data.add(i * es.width) };
                    if flat_elem {
                        self.step(st, Frame::new(es, p, cp))?;
                    } else if self.child(st, &f, i, es, p, cp)? == Visit::Deferred {
                        return Ok(());
                    }
                }
                return walk::end_step(self, st, &f);
            }
            SerialType::Tuple => {
                let n = schema.parameters.len();
                if f.idx == 0 && !self.open(b'[', b']', pretty, n == 0)? {
                    return Ok(());
                }
                let cp = child_pretty(pretty);
                for (i, fs) in schema.parameters.iter().enumerate().skip(f.idx) {
                    write_sep(self.w, i, pretty)?;
                    let p = unsafe { f.data.add(schema.offsets[i]) };
                    if self.child(st, &f, i, fs, p, cp)? == Visit::Deferred {
                        return Ok(());
                    }
                }
                return walk::end_step(self, st, &f);
            }
            SerialType::Map => {
                let n = schema.parameters.len();
                if f.idx == 0 && !self.open(b'{', b'}', pretty, n == 0)? {
                    return Ok(());
                }
                let cp = child_pretty(pretty);
                for (i, fs) in schema.parameters.iter().enumerate().skip(f.idx) {
                    write_sep(self.w, i, pretty)?;
                    if i < schema.keys.len() {
                        map_io(write_json_string(self.w, &schema.keys[i]))?;
                        map_io(self.w.write_all(if pretty.is_some() { b": " } else { b":" }))?;
                    }
                    let p = unsafe { f.data.add(schema.offsets[i]) };
                    if self.child(st, &f, i, fs, p, cp)? == Visit::Deferred {
                        return Ok(());
                    }
                }
                return walk::end_step(self, st, &f);
            }
            SerialType::Optional => {
                if f.idx > 0 {
                    return Ok(());
                }
                let relptr: RelPtr = r.read_val(0);
                if relptr == RELNULL {
                    map_io(w.write_all(b"null"))?;
                } else {
                    let inner = &schema.parameters[0];
                    let p = shm::rel2abs(relptr)?;
                    self.child(st, &f, 0, inner, p, pretty)?;
                }
            }
            SerialType::Table => {
                return Err(err("Cannot render a Table to generic JSON; use the Arrow-to-JSON path"));
            }
            SerialType::Recur => unreachable!("a back-reference resolves before it is stepped"),
        }
        Ok(())
    }
}

/// Between-element separator. Flat: `,`. Pretty: `,\n` after every element
/// except the last, plus `<indent>` before every element.
fn write_sep(w: &mut dyn Write, i: usize, pretty: Pretty) -> Result<(), MorlocError> {
    match pretty {
        None => if i > 0 { map_io(w.write_all(b","))?; },
        Some(depth) => {
            if i > 0 { map_io(w.write_all(b",\n"))?; }
            write_indent(w, depth + 1)?;
        }
    }
    Ok(())
}

fn write_indent(w: &mut dyn Write, depth: usize) -> Result<(), MorlocError> {
    // Preallocated slice so a deep indent is one write, not `depth` writes.
    const SPACES: &[u8; 128] = &[b' '; 128];
    let mut remaining = depth * 2;
    while remaining > 0 {
        let n = remaining.min(SPACES.len());
        map_io(w.write_all(&SPACES[..n]))?;
        remaining -= n;
    }
    Ok(())
}

fn err(msg: &str) -> MorlocError { MorlocError::Serialization(msg.into()) }

fn is_null(text: &str) -> bool { text.trim() == "null" }

fn found(s: &str) -> String {
    json_locate::found_at(s.trim(), 0).desc
}

/// Strip optional surrounding double-quotes and reject a fraction or
/// exponent. Returns the digit body for `decimal_to_limbs`.
fn extract_bigint_digits(text: &str) -> Result<&str, MorlocError> {
    let t = text.trim();
    let body = if t.len() >= 2 && t.starts_with('"') && t.ends_with('"') {
        &t[1..t.len() - 1]
    } else {
        t
    };
    let body = body.trim();
    if body.bytes().any(|b| b == b'.' || b == b'e' || b == b'E') {
        return Err(MorlocError::Serialization(format!(
            "expected integer for Int, got {}", found(t)
        )));
    }
    Ok(body)
}

/// Parse a fixed-width integer leaf with the slot type's own parser.
/// Operates directly on the raw JSON text, so a rejected value is reported
/// with its original magnitude verbatim.
fn parse_int<T: IntSlot>(text: &str) -> Result<T, MorlocError> {
    use std::num::IntErrorKind;
    let t = text.trim();
    let e = match T::from_str(t) {
        Ok(v) => return Ok(v),
        Err(e) => e,
    };
    let kind = if T::LO == 0 { "unsigned integer" } else { "integer" };
    let is_digits = |s: &str| !s.is_empty() && s.bytes().all(|b| b.is_ascii_digit());
    Err(match e.kind() {
        IntErrorKind::PosOverflow | IntErrorKind::NegOverflow => out_of_range::<T>(&shown::clipped(t)),
        // A negative is out of range for an unsigned slot, including "-0".
        _ if T::LO == 0 && t.strip_prefix('-').is_some_and(is_digits) => out_of_range::<T>(&shown::clipped(t)),
        _ if t.bytes().any(|b| b == b'.' || b == b'e' || b == b'E') => MorlocError::Serialization(
            format!("expected {} for {}, got {}", kind, T::NAME, found(t)),
        ),
        _ => MorlocError::Serialization(
            format!("expected {} for {}, got {}", kind, T::NAME, found(t)),
        ),
    })
}

/// A number's text without surrounding whitespace or the double quotes of
/// a JSON string (the encoder emits "nan"/"inf"/"-inf"; RawValue text for a
/// JSON string includes the quotes verbatim).
fn number_text(text: &str) -> &str {
    let t = text.trim();
    if t.len() >= 2 && t.starts_with('"') && t.ends_with('"') {
        &t[1..t.len() - 1]
    } else {
        t
    }
}

// Non-finite IEEE-754 values cannot appear as numeric literals in RFC 8259
// JSON, so they are written as the strings "nan", "inf" and "-inf". Those
// tokens read back, as does any spelling `f64::from_str` accepts
// ("Infinity", "NaN", in any case); a finite decimal beyond the type's
// range is an error.
fn parse_float(text: &str, name: &str) -> Result<f64, MorlocError> {
    let t = text.trim();
    let unquoted = number_text(text);
    if let Some(v) = parse_nonfinite(unquoted) {
        return Ok(v);
    }
    let v = f64::from_str(unquoted).map_err(|_| MorlocError::Serialization(format!(
        "expected {}, got {}", name, found(t)
    )))?;
    if v.is_infinite() && unquoted.bytes().any(|c| c.is_ascii_digit()) {
        return Err(MorlocError::Serialization(format!(
            "value {} out of range for {}", shown::clipped(t), name
        )));
    }
    Ok(v)
}

/// `parse_float` for an `F32`: the decimal is rounded once, to the nearest
/// `F32`, never through an `F64`.
fn parse_f32(text: &str) -> Result<f32, MorlocError> {
    let unquoted = number_text(text);
    if let Some(v) = parse_nonfinite(unquoted) {
        return width::f32_nearest(v);
    }
    let f = f32::from_str(unquoted).map_err(|_| MorlocError::Serialization(format!(
        "expected F32, got {}", found(text.trim())
    )))?;
    if f.is_infinite() && unquoted.bytes().any(|c| c.is_ascii_digit()) {
        return Err(MorlocError::Serialization(format!(
            "value {} out of range for F32", shown::clipped(text.trim())
        )));
    }
    Ok(f)
}

fn write_float(w: &mut dyn Write, f: f64, single: bool) -> Result<(), MorlocError> {
    map_io(w.write_all(FloatText::json(f, single).as_bytes()))
}

/// A float as text. A finite one is the fewest significant digits that
/// read back as the same F64 (or F32 when `single`), laid out as C's
/// `%.15g` (`%.7g`) lays out digits, so a normal F64 that `%.15g` already
/// wrote exactly is written the same.
pub(crate) struct FloatText {
    buf: [u8; 40],
    len: usize,
}

impl FloatText {
    /// The float as JSON: a non-finite one is the JSON string of its token.
    pub(crate) fn json(v: f64, single: bool) -> FloatText {
        Self::spelled(v, single, json_text::nonfinite_json(v))
    }

    /// The float as a delimited cell or argument: a non-finite one is its
    /// bare token.
    pub(crate) fn cell(v: f64, single: bool) -> FloatText {
        Self::spelled(v, single, json_text::nonfinite_token(v))
    }

    fn spelled(v: f64, single: bool, nonfinite: Option<&str>) -> FloatText {
        match nonfinite {
            Some(token) => {
                let mut t = FloatText { buf: [0u8; 40], len: 0 };
                t.extend(token.as_bytes());
                t
            }
            None => Self::finite(v, single),
        }
    }

    fn finite(v: f64, single: bool) -> FloatText {
        let mut rb = ryu::Buffer::new();
        #[allow(clippy::cast_possible_truncation)]
        let shortest = if single { rb.format_finite(v as f32) } else { rb.format_finite(v) };
        let (neg, s) = match shortest.strip_prefix('-') {
            Some(rest) => (true, rest),
            None => (false, shortest),
        };
        let (mant, exp) = match s.find('e') {
            Some(i) => (&s[..i], s[i + 1..].parse::<i32>().expect("ryu writes a decimal exponent")),
            None => (s, 0),
        };
        let int_len = mant.find('.').unwrap_or(mant.len());
        // `x` is the decimal exponent of the first significant digit.
        let mut x = i32::try_from(int_len).expect("ryu writes a short mantissa") - 1 + exp;
        let mut digits = [0u8; 20];
        let mut nd = 0;
        for &c in mant.as_bytes().iter().filter(|&&c| c != b'.') {
            if nd == 0 && c == b'0' {
                x -= 1;
            } else {
                digits[nd] = c;
                nd += 1;
            }
        }
        while nd > 0 && digits[nd - 1] == b'0' {
            nd -= 1;
        }

        let mut t = FloatText { buf: [0u8; 40], len: 0 };
        if neg {
            t.push(b'-');
        }
        if nd == 0 {
            t.push(b'0');
            return t;
        }
        let digits = &digits[..nd];
        let precision = if single { 7 } else { 15 };
        if x < -4 || x >= precision {
            t.push(digits[0]);
            if nd > 1 {
                t.push(b'.');
                t.extend(&digits[1..]);
            }
            t.push(b'e');
            t.push(if x < 0 { b'-' } else { b'+' });
            let e = x.unsigned_abs();
            let digit = |d: u32| b'0' + u8::try_from(d % 10).expect("a decimal digit");
            if e >= 100 {
                t.push(digit(e / 100));
            }
            t.push(digit(e / 10));
            t.push(digit(e));
        } else if x >= 0 {
            let int_digits = usize::try_from(x).expect("x is not negative here") + 1;
            if nd <= int_digits {
                t.extend(digits);
                for _ in nd..int_digits {
                    t.push(b'0');
                }
            } else {
                t.extend(&digits[..int_digits]);
                t.push(b'.');
                t.extend(&digits[int_digits..]);
            }
        } else {
            t.extend(b"0.");
            for _ in 0..(-x - 1) {
                t.push(b'0');
            }
            t.extend(digits);
        }
        t
    }

    fn push(&mut self, b: u8) {
        self.buf[self.len] = b;
        self.len += 1;
    }

    fn extend(&mut self, bs: &[u8]) {
        self.buf[self.len..self.len + bs.len()].copy_from_slice(bs);
        self.len += bs.len();
    }

    pub(crate) fn as_bytes(&self) -> &[u8] {
        &self.buf[..self.len]
    }

    pub(crate) fn as_str(&self) -> &str {
        std::str::from_utf8(self.as_bytes()).expect("float text is ASCII")
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::schema::parse_schema;
    #[must_use]
    fn setup() -> crate::ArenaShared { crate::init_test_shm() }

    /// An arbitrary-precision Int round-trips at every width.
    ///
    /// A root Int writes its limbs inside its own block while a nested one
    /// suballocates, so the two layouts are separate code and the wide
    /// cases only exercise the first through a bare `j` schema.
    #[test]
    fn a_bigint_round_trips_at_every_width() {
        let _shm = crate::own_test_registry();
        let root = parse_schema("j").unwrap();
        let nested = parse_schema("aj").unwrap();
        let cases = [
            "0",
            "7",
            "18446744073709551615",
            "18446744073709551616",
            "123456789012345678901234567890123456789012345678901234567890",
        ];
        for text in cases {
            let p = read_json_with_schema(text, &root).unwrap();
            assert_eq!(voidstar_to_json_string(p, &root).unwrap(), text, "root {}", text);
            crate::shm::shfree(p).unwrap();

            let arr = format!("[{}]", text);
            let q = read_json_with_schema(&arr, &nested).unwrap();
            assert_eq!(voidstar_to_json_string(q, &nested).unwrap(), arr, "nested {}", text);
            crate::shm::shfree(q).unwrap();
        }
    }

    /// A value read from JSON is one self-contained block.
    #[test]
    fn a_value_read_from_json_is_one_block() {
        let _shm = crate::own_test_registry();
        let mut hist = [0usize; 40];
        let cases: &[(&str, &str)] = &[
            ("i4", "42"),
            ("s", "\"hello\""),
            ("s", "\"\""),
            ("b", "true"),
            // Arbitrary-precision Int: inline when it fits in one limb,
            // and suballocated when it does not.
            ("j", "7"),
            ("j", "123456789012345678901234567890123456789012345678901234567890"),
            ("ai4", "[1,2,3]"),
            ("as", "[\"a\",\"bb\"]"),
            ("aj", "[1,123456789012345678901234567890123456789012345678901234567890]"),
            ("?i4", "null"),
            ("m21ai41cs", "{\"a\":1,\"c\":\"x\"}"),
        ];
        for (schema_str, json) in cases {
            let schema = parse_schema(schema_str).unwrap();
            // Settle whatever the first read allocates lazily.
            let warm = read_json_with_schema(json, &schema).unwrap();
            crate::shm::shfree(warm).unwrap();

            let before = crate::shm::live_block_stats(&mut hist).0;
            for _ in 0..4 {
                let p = read_json_with_schema(json, &schema).unwrap();
                crate::shm::shfree(p).unwrap();
            }
            assert_eq!(
                crate::shm::live_block_stats(&mut hist).0,
                before,
                "{} {} did not come back as one block",
                schema_str,
                json
            );
        }
    }

    /// A streamed render sub-packet writes each handler result's raw bytes
    /// in order, nothing between them; a list of lists is no whole render.
    #[test]
    fn streamed_render_batches_concatenate_each_result() {
        let _shm = setup();
        let cases: &[(&str, &str, &[u8])] = &[
            ("as", r#"["a\n","","bc"]"#, b"a\nbc"),
            ("aas", r#"[["x","","y\n"],[],["z\n"]]"#, b"xy\nz\n"),
            ("aau1", "[[104,105],[],[10]]", b"hi\n"),
            ("aaau1", "[[[104],[],[105,10]],[],[[33]]]", b"hi\n!"),
            ("au1", "[104,105]", b"hi"),
            ("aas", "[]", b""),
        ];
        for (schema_str, json, want) in cases {
            let schema = parse_schema(schema_str).unwrap();
            let p = read_json_with_schema(json, &schema).unwrap();
            let mut got = Vec::new();
            write_voidstar_raw_batches(&mut got, p, &schema).unwrap();
            assert_eq!(&got, want, "{schema_str} {json}");
            crate::shm::shfree(p).unwrap();
        }
        for (schema_str, json) in [("ai4", "[1]"), ("aai4", "[[1]]"), ("s", r#""a""#), ("?s", r#""a""#), ("t2ss", r#"["a","b"]"#)] {
            let schema = parse_schema(schema_str).unwrap();
            let p = read_json_with_schema(json, &schema).unwrap();
            assert!(write_voidstar_raw_batches(&mut Vec::new(), p, &schema).is_err(), "{schema_str}");
            crate::shm::shfree(p).unwrap();
        }
        let schema = parse_schema("aas").unwrap();
        let p = read_json_with_schema(r#"[["a"]]"#, &schema).unwrap();
        assert!(voidstar_raw_to_bytes(p, &schema).is_err());
        crate::shm::shfree(p).unwrap();
    }

    #[test]
    fn a_unit_field_writes_nothing_past_its_record() {
        let _shm = setup();
        let s = parse_schema("am31uz1ss1vz").unwrap();
        let txt = r#"[{"u":null,"s":"abc","v":null},{"u":null,"s":"defg","v":null}]"#;
        let p = read_json_with_schema(txt, &s).unwrap();
        assert_eq!(voidstar_to_json_string(p, &s).unwrap(), txt);
        crate::shm::shfree(p).unwrap();
    }
    #[test] fn test_int()     { let _shm = setup(); let s = parse_schema("i4").unwrap(); let p = read_json_with_schema("42", &s).unwrap(); assert_eq!(voidstar_to_json_string(p, &s).unwrap(), "42"); }
    #[test] fn test_string()  { let _shm = setup(); let s = parse_schema("s").unwrap(); let p = read_json_with_schema("\"hello\"", &s).unwrap(); assert_eq!(voidstar_to_json_string(p, &s).unwrap(), "\"hello\""); }
    #[test] fn test_bool()    { let _shm = setup(); let s = parse_schema("b").unwrap(); let p = read_json_with_schema("true", &s).unwrap(); assert_eq!(voidstar_to_json_string(p, &s).unwrap(), "true"); }
    #[test] fn test_array()   { let _shm = setup(); let s = parse_schema("ai4").unwrap(); let p = read_json_with_schema("[1,2,3]", &s).unwrap(); assert_eq!(voidstar_to_json_string(p, &s).unwrap(), "[1,2,3]"); }
    #[test] fn test_opt_some(){ let _shm = setup(); let s = parse_schema("?i4").unwrap(); let p = read_json_with_schema("5", &s).unwrap(); assert_eq!(voidstar_to_json_string(p, &s).unwrap(), "5"); }
    #[test] fn test_opt_null(){ let _shm = setup(); let s = parse_schema("?i4").unwrap(); let p = read_json_with_schema("null", &s).unwrap(); assert_eq!(voidstar_to_json_string(p, &s).unwrap(), "null"); }

    /// WIRE-12: a byte list is read from an integer list or a base64
    /// string, in either alphabet, padded or not, at every position.
    #[test]
    fn a_byte_list_reads_from_base64() {
        let _shm = setup();
        let cases: &[(&str, &str, &str)] = &[
            ("au1", r#""aGk=""#, "[104,105]"),
            ("au1", r#""aGk""#, "[104,105]"),
            ("au1", r#""+/8=""#, "[251,255]"),
            ("au1", r#""-_8=""#, "[251,255]"),
            ("au1", r#""-_8""#, "[251,255]"),
            ("au1", r#""""#, "[]"),
            ("au1", r#""+\/8=""#, "[251,255]"),
            ("au1", r#""aGk=""#, "[104,105]"),
            ("au1", "[104,105]", "[104,105]"),
            ("a:4u1", r#""AQIDBA==""#, "[1,2,3,4]"),
            ("m15bytesau1", r#"{"bytes":"aGk="}"#, r#"{"bytes":[104,105]}"#),
            ("?au1", r#""aGk=""#, "[104,105]"),
            ("aau1", r#"["aGk=",[1,2],""]"#, "[[104,105],[1,2],[]]"),
        ];
        for (schema_str, json, want) in cases {
            let schema = parse_schema(schema_str).unwrap();
            let p = read_json_with_schema(json, &schema).unwrap_or_else(|e| panic!("{schema_str} {json}: {e}"));
            assert_eq!(voidstar_to_json_string(p, &schema).unwrap(), *want, "{schema_str} {json}");
            crate::shm::shfree(p).unwrap();
        }
    }

    /// CLI-21: a byte list is one JSON-lines item; a list of byte lists is
    /// one per line.
    #[test]
    fn a_byte_list_is_one_jsonl_item() {
        let _shm = setup();
        let lines = |schema_str: &str, json: &str| {
            let schema = parse_schema(schema_str).unwrap();
            let ptr = read_json_with_schema(json, &schema).unwrap();
            let mut buf = Vec::new();
            unsafe { write_jsonl(ptr, Form::Default(&schema), &mut buf) }.unwrap();
            String::from_utf8(buf).unwrap()
        };
        assert_eq!(lines("au1", "[1,2,3]"), "[1,2,3]\n");
        assert_eq!(lines("a:2u1", "[1,2]"), "[1,2]\n");
        assert_eq!(lines("aau1", "[[1],[2,3]]"), "[1]\n[2,3]\n");
        assert_eq!(lines("au2", "[1,2]"), "1\n2\n");
    }

    /// WIRE-13: a writer schema writes its marked byte lists as padded
    /// standard base64 and every other value as the default writer does;
    /// only a writer schema's hints choose a form.
    #[test]
    fn a_writer_schema_writes_its_marked_byte_lists_as_base64() {
        let _shm = setup();
        let written = |schema_str: &str, writer: &str, json: &str| {
            let schema = parse_schema(schema_str).unwrap();
            let ws = WriterSchema::parse(writer, &schema).unwrap();
            let ptr = read_json_with_schema(json, &schema).unwrap();
            let flat = voidstar_to_json_string_as(ptr, Form::Written(&ws)).unwrap();
            let mut lines = Vec::new();
            unsafe { write_jsonl(ptr, Form::Written(&ws), &mut lines) }.unwrap();
            let mut pretty = Vec::new();
            to_json(ptr, Form::Written(&ws), &mut pretty, Some(0)).unwrap();
            (flat, String::from_utf8(lines).unwrap(), String::from_utf8(pretty).unwrap())
        };
        let (flat, lines, pretty) = written("au1", "<base64>au1", "[104,105]");
        assert_eq!(flat, r#""aGk=""#);
        assert_eq!(lines, "\"aGk=\"\n");
        assert_eq!(pretty, r#""aGk=""#);
        assert_eq!(written("au1", "<base64>au1", "[]").0, r#""""#);
        assert_eq!(written("a:3u1", "<base64>a:3u1", "[255,254,253]").0, r#""//79""#);
        assert_eq!(written("?au1", "?<base64>au1", "[1]").0, r#""AQ==""#);
        assert_eq!(written("?au1", "?<base64>au1", "null").0, "null");
        assert_eq!(
            written("m21x<numpy>au11yau1", "m21x<base64>au11yau1", r#"{"x":[1,2,3],"y":[1,2,3]}"#).0,
            r#"{"x":"AQID","y":[1,2,3]}"#
        );
        assert_eq!(
            written("aau1", "a<base64>au1", "[[1],[2,3]]").1,
            "\"AQ==\"\n\"AgM=\"\n"
        );
        assert_eq!(
            written("&11m21b<base64>au11na^11", "&11m21b<base64>au11na^11", r#"{"b":[1],"n":[{"b":[2],"n":[]}]}"#).0,
            r#"{"b":"AQ==","n":[{"b":"Ag==","n":[]}]}"#
        );
        let big: Vec<u8> = (0..200_000u32).map(|i| (i * 7 % 251) as u8).collect();
        let json = serde_json::to_string(&big).unwrap();
        use base64::Engine;
        let want = format!("\"{}\"", base64::engine::general_purpose::STANDARD.encode(&big));
        assert_eq!(written("au1", "<base64>au1", &json).0, want);

        let hinted = parse_schema("<base64>au1").unwrap();
        let ptr = read_json_with_schema("[1,2]", &hinted).unwrap();
        assert_eq!(voidstar_to_json_string(ptr, &hinted).unwrap(), "[1,2]");
    }

    /// WIRE-12: malformed base64 is refused rather than guessed at.
    #[test]
    fn malformed_base64_is_refused() {
        let _shm = setup();
        let cases: &[(&str, &str)] = &[
            ("au1", r#""aG k=""#),
            ("au1", r#""aGk=\n""#),
            ("au1", r#""QR==""#),
            ("au1", r#""+_8=""#),
            ("au1", r#""a===""#),
            ("au1", r#""aGk==""#),
            ("au1", r#""a""#),
            ("au1", r#""aG=""#),
            ("au1", r#""AQ=""#),
            ("a:4u1", r#""AQID""#),
            ("aau1", r#"["aGk=","QR=="]"#),
            ("ai4", r#""aGk=""#),
            ("au2", r#""aGk=""#),
        ];
        for (schema_str, json) in cases {
            let schema = parse_schema(schema_str).unwrap();
            assert!(read_json_with_schema(json, &schema).is_err(), "{schema_str} {json} was accepted");
        }
    }

    /// WIRE-14: an alphabet sequence is one JSON string, each character
    /// the byte of its code point, and a single symbol a one-character
    /// string, at every position; it writes back the same.
    #[test]
    fn an_alphabet_reads_and_writes_as_a_string() {
        let _shm = setup();
        let cases: &[(&str, &str, &str)] = &[
            ("aA4ACGT", r#""GATTACA""#, r#""GATTACA""#),
            ("aA4ACGT", r#""""#, r#""""#),
            ("aA4ACGT", r#""GAT""#, r#""GAT""#),
            ("A4ACGT", r#""G""#, r#""G""#),
            ("a:3A4ACGT", r#""ACG""#, r#""ACG""#),
            ("?aA4ACGT", "null", "null"),
            ("?aA4ACGT", r#""TT""#, r#""TT""#),
            ("?A4ACGT", r#""T""#, r#""T""#),
            ("aaA4ACGT", r#"["AC","","G"]"#, r#"["AC","","G"]"#),
            ("m11sA4ACGT", r#"{"s":"A"}"#, r#"{"s":"A"}"#),
            ("m21saA4ACGT1nai4", r#"{"s":"CAT","n":[1]}"#, r#"{"s":"CAT","n":[1]}"#),
            ("aA5%00%22%5C%E9%FF", r#""\u0000\"\\\u00e9\u00ff""#, "\"\\u0000\\\"\\\\\u{e9}\u{ff}\""),
            ("aA2%0Aa", "\"a\\na\"", "\"a\\na\""),
        ];
        for (schema_str, json, want) in cases {
            let schema = parse_schema(schema_str).unwrap();
            let p = read_json_with_schema(json, &schema).unwrap_or_else(|e| panic!("{schema_str} {json}: {e}"));
            assert_eq!(voidstar_to_json_string(p, &schema).unwrap(), *want, "{schema_str} {json}");
            crate::shm::shfree(p).unwrap();
        }
        let schema = parse_schema("aA5%00%22%5C%E9%FF").unwrap();
        let p = read_json_with_schema("\"\u{e9}\u{ff}\"", &schema).unwrap();
        let arr = unsafe { &*(p as *const crate::shm::Array) };
        let bytes = unsafe { std::slice::from_raw_parts(crate::shm::rel2abs(arr.data).unwrap(), arr.size) };
        assert_eq!(bytes, [0xE9, 0xFF]);
        crate::shm::shfree(p).unwrap();
    }

    /// WIRE-14: an alphabet value is refused when a character is above
    /// U+00FF or not a symbol, when it is a JSON array or a constructor
    /// name, and when its length is wrong.
    #[test]
    fn an_alphabet_refuses_what_is_not_its_symbols() {
        let _shm = setup();
        let cases: &[(&str, &str)] = &[
            ("aA4ACGT", r#""ACN""#),
            ("aA2%09A", "\"A\tA\""),
            ("aA4ACGT", r#""acgt""#),
            ("aA4ACGT", "\"A\u{100}\""),
            ("aA4ACGT", r#""A\u0100""#),
            ("aA4ACGT", r#"["A","C"]"#),
            ("aA4ACGT", "[65]"),
            ("aA4ACGT", "65"),
            ("A4ACGT", r#""AC""#),
            ("A4ACGT", r#""""#),
            ("A4ACGT", r#""N""#),
            ("A4ACGT", "65"),
            ("A4ACGT", "A"),
            ("a:3A4ACGT", r#""AC""#),
            ("aaA4ACGT", r#"["AC","AN"]"#),
            ("m11sA4ACGT", r#"{"s":"AA"}"#),
            ("aA1%E9", "\"\u{e8}\""),
        ];
        for (schema_str, json) in cases {
            let schema = parse_schema(schema_str).unwrap();
            assert!(read_json_with_schema(json, &schema).is_err(), "{schema_str} {json} was accepted");
        }
    }

    /// `-f raw` writes an alphabet sequence as its bytes.
    #[test]
    fn an_alphabet_sequence_is_raw_bytes() {
        let _shm = setup();
        let raw = |schema_str: &str, json: &str| {
            let schema = parse_schema(schema_str).unwrap();
            let ptr = read_json_with_schema(json, &schema).unwrap();
            let bytes = voidstar_raw_to_bytes(ptr, &schema).unwrap();
            crate::shm::shfree(ptr).unwrap();
            bytes
        };
        assert_eq!(raw("aA3%00A%FF", r#""A\u0000\u00ff""#), [b'A', 0, 0xFF]);
        assert_eq!(raw("aaA2AC", r#"["AC","CA"]"#), *b"ACCA");
    }

    /// CLI-5: `-f raw` writes a list of fixed-width integers as its elements'
    /// little-endian bytes, a string as its bytes, and an optional as its
    /// value or nothing.
    #[test]
    fn integer_lists_and_strings_are_raw_bytes() {
        let _shm = setup();
        let raw = |schema_str: &str, json: &str| {
            let schema = parse_schema(schema_str).unwrap();
            let ptr = read_json_with_schema(json, &schema).unwrap();
            let bytes = voidstar_raw_to_bytes(ptr, &schema);
            crate::shm::shfree(ptr).unwrap();
            bytes
        };
        assert_eq!(raw("ai1", "[-1, 2]").unwrap(), [0xFF, 2]);
        assert_eq!(raw("ai2", "[1, -1]").unwrap(), [1, 0, 0xFF, 0xFF]);
        assert_eq!(raw("au4", "[258]").unwrap(), [2, 1, 0, 0]);
        assert_eq!(raw("ai8", "[-2]").unwrap(), [0xFE, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF]);
        assert_eq!(raw("a:2u2", "[1, 2]").unwrap(), [1, 0, 2, 0]);
        assert_eq!(raw("ai4", "[]").unwrap(), Vec::<u8>::new());
        assert_eq!(raw("s", r#""h\u00e9""#).unwrap(), [b'h', 0xC3, 0xA9]);
        assert_eq!(raw("?au2", "[7]").unwrap(), [7, 0]);
        assert_eq!(raw("?au2", "null").unwrap(), Vec::<u8>::new());
        for (schema_str, json) in [("af8", "[1.0]"), ("ab", "[true]"), ("aai4", "[[1]]"), ("j", "1"), ("i4", "1")] {
            assert!(raw(schema_str, json).is_err(), "{schema_str}");
        }
    }

    /// CLI-21: an alphabet sequence is one JSON-lines item.
    #[test]
    fn an_alphabet_sequence_is_one_jsonl_item() {
        let _shm = setup();
        let lines = |schema_str: &str, json: &str| {
            let schema = parse_schema(schema_str).unwrap();
            let ptr = read_json_with_schema(json, &schema).unwrap();
            let mut buf = Vec::new();
            unsafe { write_jsonl(ptr, Form::Default(&schema), &mut buf) }.unwrap();
            String::from_utf8(buf).unwrap()
        };
        assert_eq!(lines("aA4ACGT", r#""ACGT""#), "\"ACGT\"\n");
        assert_eq!(lines("aaA4ACGT", r#"["A","CG"]"#), "\"A\"\n\"CG\"\n");
    }

    // Record `{m :: i4, n :: i4}` -- schema encoding `m21mi41ni4`.
    fn rec2_schema() -> Schema { parse_schema("m21mi41ni4").unwrap() }

    /// Whatever the loader accepts, the writer prints back as the same
    /// JSON document, for random values over every schema shape.
    #[test]
    fn test_random_values_round_trip() {
        let _shm = setup();
        let schemas = crate::deep_tests::SHAPES;
        let mut g = crate::test_support::Rng(0x9e3779b97f4a7c15);
        for schema_str in schemas {
            let schema = parse_schema(schema_str).unwrap();
            for _ in 0..40 {
                let text = g.value(&schema, &schema, 0);
                let ptr = read_json_with_schema(&text, &schema)
                    .unwrap_or_else(|e| panic!("{schema_str}: {text}: {e}"));
                let out = voidstar_to_json_string(ptr, &schema).unwrap();
                let a: serde_json::Value = serde_json::from_str(&text).unwrap();
                let b: serde_json::Value = serde_json::from_str(&out).unwrap();
                let res = crate::recur::Resolver::new(&schema);
                assert_eq!(normalize(&res, &schema, a), b, "{schema_str}: {text} -> {out}");
            }
        }
    }

    /// The document as the writer would have spelt it: array-form records
    /// become objects and back-references take their declaration's shape.
    fn normalize(res: &crate::recur::Resolver<'_>, s: &Schema, v: serde_json::Value) -> serde_json::Value {
        use serde_json::Value;
        let s = res.resolve(s).unwrap();
        match (s.serial_type, v) {
            (SerialType::Map, Value::Array(items)) => Value::Object(
                s.keys.iter().cloned().zip(items.into_iter().zip(s.parameters.iter()).map(|(x, p)| normalize(res, p, x))).collect(),
            ),
            (SerialType::Map, Value::Object(m)) => Value::Object(
                m.into_iter()
                    .map(|(k, x)| {
                        let i = s.keys.iter().position(|kk| *kk == k).unwrap();
                        (k, normalize(res, &s.parameters[i], x))
                    })
                    .collect(),
            ),
            (SerialType::Tuple, Value::Array(items)) => Value::Array(
                items.into_iter().zip(s.parameters.iter()).map(|(x, p)| normalize(res, p, x)).collect(),
            ),
            (SerialType::Array, Value::Array(items)) => Value::Array(
                items.into_iter().map(|x| normalize(res, &s.parameters[0], x)).collect(),
            ),
            (SerialType::Optional, Value::Null) => Value::Null,
            (SerialType::Optional, x) => normalize(res, &s.parameters[0], x),
            (SerialType::Variant, Value::Object(m)) => Value::Object(
                m.into_iter()
                    .map(|(k, x)| {
                        let i = s.keys.iter().position(|kk| *kk == k).unwrap();
                        (k, normalize(res, &s.parameters[i], x))
                    })
                    .collect(),
            ),
            (_, x) => x,
        }
    }

    #[test]
    fn test_record_missing_field_errors() {
        let _shm = setup();
        let s = rec2_schema();
        let r = read_json_with_schema("{\"m\":1}", &s);
        let msg = r.err().expect("missing field must error").to_string();
        assert!(msg.contains("missing field 'n'"), "got: {}", msg);
    }

    #[test]
    fn a_record_may_leave_out_only_its_optional_fields() {
        let _shm = setup();
        // {a = Int, b = ?Str, c = ?{x = Int, y = ?Int}}
        let s = parse_schema("m31aj1b?s1c?m21xj1y?j").unwrap();
        let read = |text: &str| {
            let p = read_json_with_schema(text, &s).unwrap();
            let c = crate::cschema::CSchema::from_rust(&s);
            unsafe {
                let mut e = std::ptr::null_mut();
                let j = crate::json_ffi::voidstar_to_json_string(p as *const std::ffi::c_void, c, &mut e);
                std::ffi::CStr::from_ptr(j).to_str().unwrap().to_string()
            }
        };
        assert_eq!(read(r#"{"a":1}"#), r#"{"a":1,"b":null,"c":null}"#);
        assert_eq!(read(r#"{"c":{"x":0},"a":1}"#), r#"{"a":1,"b":null,"c":{"x":0,"y":null}}"#);
        let refused = |text: &str| read_json_with_schema(text, &s).err().expect(text).to_string();
        assert!(refused(r#"{"b":"x"}"#).contains("missing field 'a'"));
        assert!(refused(r#"{"a":1,"B":"x"}"#).contains("did you mean 'b'?"));
        assert!(refused(r#"{"a":1,"c":{"x":1,"z":2}}"#).contains("'z' is not a field"));
        assert!(refused(r#"{"a":1,"b":null,"b":null}"#).contains("given twice"));
        assert!(refused("[1]").contains("exactly 3 items"));
    }

    #[test]
    fn test_record_array_wrong_length_errors() {
        let _shm = setup();
        let s = rec2_schema();
        let r = read_json_with_schema("[1]", &s);
        let msg = r.err().expect("short array must error").to_string();
        assert!(msg.contains("exactly 2 items"), "got: {}", msg);
    }

    #[test]
    fn test_partial_load_full_object() {
        let _shm = setup();
        let s = rec2_schema();
        let v = load_record_fields_from_json("{\"m\":7,\"n\":11}", &s).unwrap();
        assert_eq!(v.len(), 2);
        assert!(v[0].is_some());
        assert!(v[1].is_some());
    }

    #[test]
    fn test_partial_load_partial_object() {
        let _shm = setup();
        let s = rec2_schema();
        let v = load_record_fields_from_json("{\"m\":7}", &s).unwrap();
        assert_eq!(v.len(), 2);
        assert!(v[0].is_some(), "present field should be Some");
        assert!(v[1].is_none(), "absent field should be None");
    }

    #[test]
    fn test_partial_load_unknown_field_errors() {
        let _shm = setup();
        let s = rec2_schema();
        let r = load_record_fields_from_json("{\"m\":7,\"oops\":1}", &s);
        let msg = r.err().expect("unknown key must error").to_string();
        assert!(msg.contains("'oops' is not a field"), "got: {}", msg);
    }

    #[test]
    fn test_partial_load_array_must_be_complete() {
        let _shm = setup();
        let s = rec2_schema();
        let r = load_record_fields_from_json("[1]", &s);
        let msg = r.err().expect("short array must error").to_string();
        assert!(msg.contains("exactly 2 items"), "got: {}", msg);

        let v = load_record_fields_from_json("[1,2]", &s).unwrap();
        assert!(v.iter().all(|x| x.is_some()));
    }

    #[test]
    fn test_partial_load_non_map_schema_errors() {
        let _shm = setup();
        let s = parse_schema("i4").unwrap();
        let r = load_record_fields_from_json("42", &s);
        assert!(r.is_err());
    }

    // A Write impl that returns BrokenPipe after `n` successful bytes.
    struct PipeAfter {
        remaining: usize,
        written: Vec<u8>,
    }
    impl std::io::Write for PipeAfter {
        fn write(&mut self, buf: &[u8]) -> std::io::Result<usize> {
            if self.remaining == 0 {
                return Err(std::io::Error::new(
                    std::io::ErrorKind::BrokenPipe,
                    "test: pipe closed",
                ));
            }
            let n = buf.len().min(self.remaining);
            self.written.extend_from_slice(&buf[..n]);
            self.remaining -= n;
            if self.remaining == 0 && n < buf.len() {
                return Err(std::io::Error::new(
                    std::io::ErrorKind::BrokenPipe,
                    "test: pipe closed mid-write",
                ));
            }
            Ok(n)
        }
        fn flush(&mut self) -> std::io::Result<()> { Ok(()) }
    }

    #[test]
    fn test_write_json_streams_without_buffering() {
        let _shm = setup();
        let s = parse_schema("ai4").unwrap();
        let raw = "[".to_string() + &(0..100).map(|i| i.to_string()).collect::<Vec<_>>().join(",") + "]";
        let p = read_json_with_schema(&raw, &s).unwrap();
        let expected = voidstar_to_json_string(p, &s).unwrap();

        let mut sink: Vec<u8> = Vec::new();
        write_json_as(p, Form::Default(&s), &mut sink).unwrap();
        assert_eq!(String::from_utf8(sink).unwrap(), expected);
    }

    #[test]
    fn test_write_json_maps_broken_pipe_to_pipe_closed() {
        let _shm = setup();
        let s = parse_schema("ai4").unwrap();
        let p = read_json_with_schema("[1,2,3,4,5]", &s).unwrap();
        let mut sink = PipeAfter { remaining: 0, written: Vec::new() };
        let r = write_json_as(p, Form::Default(&s), &mut sink);
        assert!(
            matches!(r, Err(MorlocError::PipeClosed)),
            "expected PipeClosed, got {:?}", r,
        );
    }

    #[test]
    fn test_write_json_pipe_closed_partway() {
        let _shm = setup();
        // Accept a few bytes, then fail: the error must still be PipeClosed.
        let s = parse_schema("ai4").unwrap();
        let p = read_json_with_schema("[100,200,300,400,500,600]", &s).unwrap();
        let mut sink = PipeAfter { remaining: 4, written: Vec::new() };
        let r = write_json_as(p, Form::Default(&s), &mut sink);
        assert!(
            matches!(r, Err(MorlocError::PipeClosed)),
            "expected PipeClosed after partial write, got {:?}", r,
        );
        assert!(!sink.written.is_empty(), "walker held back all output before first failure");
    }

    fn bits_stream(seed: u64) -> impl Iterator<Item = u64> {
        let mut x = seed;
        std::iter::repeat_with(move || {
            x = x.wrapping_add(0x9e3779b97f4a7c15);
            let mut z = x;
            z = (z ^ (z >> 30)).wrapping_mul(0xbf58476d1ce4e5b9);
            z = (z ^ (z >> 27)).wrapping_mul(0x94d049bb133111eb);
            z ^ (z >> 31)
        })
    }

    fn c_g(v: f64, prec: i32) -> String {
        let mut buf = [0u8; 64];
        let n = unsafe {
            libc::snprintf(buf.as_mut_ptr() as *mut libc::c_char, buf.len(), b"%.*g\0".as_ptr() as *const libc::c_char, prec, v)
        };
        String::from_utf8(buf[..usize::try_from(n).unwrap()].to_vec()).unwrap()
    }

    /// Every finite F64 written as JSON reads back as the same bits.
    #[test]
    fn json_f64_round_trips() {
        let _shm = setup();
        let schema = parse_schema("af8").unwrap();
        let mut xs: Vec<f64> = bits_stream(1).map(f64::from_bits).filter(|x| x.is_finite()).take(50_000).collect();
        xs.extend([0.1 + 0.2, 1.0 / 3.0, 9007199254740994.0, -0.0, 0.0, f64::MAX, f64::MIN_POSITIVE, 5e-324, 1e15, 1e16, 1e-5, 1e-4, 123456789012345680.0]);
        let text = serde_json::to_string(&xs).unwrap();
        let p = read_json_with_schema(&text, &schema).unwrap();
        let out = voidstar_to_json_string(p, &schema).unwrap();
        crate::shm::shfree(p).unwrap();
        let q = read_json_with_schema(&out, &schema).unwrap();
        let arr = unsafe { &*(q as *const crate::shm_types::Array) };
        let data = crate::shm::rel2abs(arr.data).unwrap() as *const f64;
        for (i, x) in xs.iter().enumerate() {
            let y = unsafe { *data.add(i) };
            assert_eq!(x.to_bits(), y.to_bits(), "{x:e} came back as {y:e}");
        }
        crate::shm::shfree(q).unwrap();
    }

    /// Every finite F32 written as JSON reads back as the same bits,
    /// including values whose shortest text is misread through an F64.
    #[test]
    fn json_f32_round_trips() {
        let _shm = setup();
        let schema = parse_schema("af4").unwrap();
        let mut xs: Vec<f32> = bits_stream(2).map(|b| f32::from_bits(u32::try_from(b >> 32).unwrap())).filter(|x| x.is_finite()).take(50_000).collect();
        xs.extend([16777215.0, 0.33333334, f32::MAX, f32::MIN_POSITIVE, 1e-45, f32::from_bits(0x15ae43fd), f32::from_bits(0x95ae43fd)]);
        let p = read_json_with_schema(&serde_json::to_string(&xs).unwrap(), &schema).unwrap();
        let out = voidstar_to_json_string(p, &schema).unwrap();
        crate::shm::shfree(p).unwrap();
        let q = read_json_with_schema(&out, &schema).unwrap();
        let arr = unsafe { &*(q as *const crate::shm_types::Array) };
        let data = crate::shm::rel2abs(arr.data).unwrap() as *const f32;
        for (i, x) in xs.iter().enumerate() {
            let y = unsafe { *data.add(i) };
            assert_eq!(x.to_bits(), y.to_bits(), "{x:e} came back as {y:e}");
        }
        crate::shm::shfree(q).unwrap();
    }

    /// A decimal beyond the range of its float type is an error, not an
    /// infinity; the infinity tokens still read.
    #[test]
    fn json_float_overflow_is_an_error() {
        let _shm = setup();
        for sch in ["f8", "f4", "af8"] {
            let schema = parse_schema(sch).unwrap();
            let text = if sch.starts_with('a') { "[1, 1e400]" } else { "-1e400" };
            assert!(read_json_with_schema(text, &schema).is_err(), "{sch} {text}");
            let p = read_json_with_schema(if sch.starts_with('a') { "[\"inf\"]" } else { "\"-inf\"" }, &schema).unwrap();
            crate::shm::shfree(p).unwrap();
        }
    }

    /// The decimal nearest an F32 is read as that F32, not as the F32
    /// nearest the F64 nearest the decimal.
    #[test]
    fn json_f32_reads_without_double_rounding() {
        let _shm = setup();
        let schema = parse_schema("f4").unwrap();
        let p = read_json_with_schema("7.038531e-26", &schema).unwrap();
        assert_eq!(unsafe { *(p as *const u32) }, 0x15ae43fd);
        crate::shm::shfree(p).unwrap();
    }

    /// A normal F64 that `%.15g` already wrote exactly is written as before.
    #[test]
    fn json_f64_text_matches_printf_where_printf_round_trips() {
        let _shm = setup();
        let schema = parse_schema("f8").unwrap();
        let short = bits_stream(3).take(20_000).map(|b| {
            let digits = (b % 1_000_000_000_000_000) as f64;
            digits * 10f64.powi(i32::try_from(b >> 50).unwrap() % 40 - 30)
        });
        let wide = bits_stream(4).map(f64::from_bits).filter(|x| x.is_finite()).take(20_000);
        for x in short.chain(wide).chain([1e15, 1e-5, 1e-4, 0.0, -0.0, 100.0, 1.5e300]) {
            let old = c_g(x, 15);
            if !(x.is_normal() || x == 0.0) || old.parse::<f64>().unwrap().to_bits() != x.to_bits() {
                continue;
            }
            let p = read_json_with_schema(&serde_json::to_string(&x).unwrap(), &schema).unwrap();
            assert_eq!(voidstar_to_json_string(p, &schema).unwrap(), old, "{x:e}");
            crate::shm::shfree(p).unwrap();
        }
    }

    /// The report a rejected value of user text gives (CLI-23).
    fn report(text: &str, schema: &str) -> morloc_runtime_types::input_report::InputReport {
        let _shm = setup();
        let s = parse_schema(schema).unwrap();
        match read_json_text(None, text, &s, TextKind::Verbatim) {
            Err(MorlocError::Input(r)) => *r,
            Err(e) => panic!("not an input report: {e}"),
            Ok(_) => panic!("{text} was accepted as {schema}"),
        }
    }

    #[test]
    fn input_report_names_path_expected_and_found() {
        let r = report("ggg", "j");
        assert_eq!((r.path.as_str(), r.message.as_str()), ("", "expected an integer, got the bare word 'ggg'"));
        assert_eq!(r.excerpt, "", "a whole-input value is quoted in the message alone");

        let t = r#"[[1,[1.0,2]],[2,[3,"x"]]]"#;
        let r = report(t, "at2jaf8");
        assert_eq!(r.path, ".[1][1][1]");
        assert_eq!(r.message, "expected a number, got the string \"x\"");
        assert_eq!(r.excerpt, format!("{}\n{}^^^", t, " ".repeat(t.find("\"x\"").unwrap())));
        assert_eq!(r.location, "");

        let r = report("[[1,[1.0,2]],[2,[3,abc]]]", "at2jaf8");
        assert_eq!((r.path.as_str(), r.message.as_str()), (".[1][1][1]", "expected a number, got the bare word 'abc'"));

        let r = report("[1,300]", "au1");
        assert_eq!((r.path.as_str(), r.message.as_str()), (".[1]", "expected an integer from 0 to 255, got the number 300"));

        let r = report("3.5", "j");
        assert_eq!(r.message, "expected an integer, got the number 3.5");
    }

    #[test]
    fn input_report_text_after_the_value_is_not_a_wrong_value() {
        let r = report("3 4", "f8");
        assert_eq!(r.message, "not valid JSON: trailing characters, got the number 4");
        let r = report("[1] abc", "aj");
        assert_eq!(r.message, "not valid JSON: trailing characters, got the bare word 'abc'");
        let r = report("rather warm", "f8");
        assert_eq!(r.message, "expected a number, got the string 'rather warm'");
    }

    #[test]
    fn input_report_syntax_errors_are_marked() {
        let t = "[[1,[1.0,2]],[2,[3,4]]";
        let r = report(t, "at2jaf8");
        assert!(r.message.starts_with("not valid JSON: EOF while parsing a list"), "{}", r.message);
        assert_eq!(r.path, "", "the end of the input names no member");
        assert_eq!(r.excerpt, format!("{}\n{}^", t, " ".repeat(t.len())));
        let r = report("[1,2,]", "aj");
        assert!(r.message.starts_with("not valid JSON"), "{}", r.message);
        let r = report("{'a': 1}", "m11aj");
        assert!(r.message.starts_with("not valid JSON"), "{}", r.message);
    }

    #[test]
    fn input_report_offsets_are_in_the_users_text() {
        let t = "  \n [1, \"x\"]";
        let r = report(t, "aj");
        assert_eq!(r.path, ".[1]");
        assert_eq!(r.location, "line 2, column 6");
        assert_eq!(r.excerpt, " [1, \"x\"]\n     ^^^");

        let t = "{\r\n \"a\": [1,\r\n  true]\r\n}\r\n";
        let r = report(t, "m11aaj");
        assert_eq!((r.path.as_str(), r.location.as_str()), (".a[1]", "line 3, column 3"));

        let t = "[\"\u{e9}\u{e9}\", 5]";
        let r = report(t, "as");
        assert_eq!(r.path, ".[1]");
        assert_eq!(r.excerpt, format!("{}\n{}^", t, " ".repeat(7)));
    }

    #[test]
    fn input_report_records() {
        let rec = "m34names4agesaj4tagsat2sb";
        let r = report(r#"{"name":"a","agse":[1],"tags":[]}"#, rec);
        assert_eq!(r.path, "");
        assert!(r.message.contains("'ages'") && r.message.contains("'agse'"), "{}", r.message);

        let r = report(r#"{"name":"a","ages":[1],"ages":[2],"tags":[]}"#, rec);
        assert!(r.message.contains("'ages' is given twice"), "{}", r.message);

        let r = report(r#"["a",[1],[["t",1]]]"#, rec);
        assert_eq!(r.path, ".[2][0][1] (field tags)");
        assert_eq!(r.message, "expected true or false, got the number 1");

        let r = report(r#"["a",[1]]"#, rec);
        assert!(r.message.contains("exactly 3 items") && r.message.contains("a list of 2 items"), "{}", r.message);

        let r = report(r#"{"inner":{"x":1}}"#, "m15innerm21xj1yj");
        assert_eq!(r.path, ".inner");
        assert!(r.message.contains("'y'"), "{}", r.message);
    }

    #[test]
    fn input_report_missing_field_after_a_recursive_child() {
        let ll = "&2LLm24heads4tail?^2LL";
        let r = report(r#"{"tail":{"head":"b","tail":null}}"#, ll);
        assert_eq!(r.path, "");
        assert!(r.message.contains("'head'"), "{}", r.message);
        let r = report(r#"{"head":"a","tail":{"tail":{"head":"c","tail":null}}}"#, ll);
        assert_eq!(r.path, ".tail");
        assert!(r.message.contains("'head'"), "{}", r.message);
        let r = report(r#"{"head":"a","tail":{"head":"b","tail":{"head":7,"tail":null}}}"#, ll);
        assert_eq!(r.path, ".tail.tail.head");
        assert_eq!(r.message, "expected a string, got the number 7");
    }

    #[test]
    fn input_report_enums_bytes_and_tuples() {
        let r = report("Purple", "e33Red5Green4Blue");
        assert_eq!(r.message, "expected one of Red, Green, Blue, got the bare word 'Purple'");
        let r = report(r#"["Red","Purple"]"#, "ae33Red5Green4Blue");
        assert_eq!((r.path.as_str(), r.message.as_str()), (".[1]", "expected one of Red, Green, Blue, got the string \"Purple\""));

        let r = report(r#""ab=""#, "au1");
        assert!(r.message.contains("base64") && r.message.contains("padding"), "{}", r.message);

        let r = report("[1,[2,3,4]]", "t2jt2jj");
        assert_eq!((r.path.as_str(), r.message.as_str()), (".[1]", "expected a list of 2 items, got a list of 3 items"));
    }

    #[test]
    fn an_enum_name_may_be_spelled_with_escapes() {
        let _shm = setup();
        let s = parse_schema("e33Red5Green4Blue").unwrap();
        assert!(read_json_with_schema("\"\\u0052ed\"", &s).is_ok());
    }

    #[test]
    fn generated_text_gives_a_plain_message() {
        let _shm = setup();
        let s = parse_schema("aj").unwrap();
        match read_json_with_schema(r#"[1,"x"]"#, &s) {
            Err(MorlocError::Other(m)) => assert_eq!(m, "expected an integer, got the string \"x\""),
            other => panic!("{:?}", other.map(|_| ())),
        }
    }

    #[test]
    fn an_internal_failure_is_not_an_input_report() {
        let _shm = setup();
        let s = parse_schema("T").unwrap();
        let e = read_json_text(None, "[1]", &s, TextKind::Verbatim).map(|_| ()).unwrap_err();
        assert!(!matches!(e, MorlocError::Input(_) | MorlocError::InputAt(_)), "{e}");
    }

}
