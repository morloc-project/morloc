//! Locating a rejected JSON value in its text (CLI-23): the path to it,
//! a description of the token found there, and the line with the token
//! marked.

use crate::error::MorlocError;
use crate::schema::{Schema, SerialType};
use morloc_runtime_types::error::InputAt;
use morloc_runtime_types::input_report::InputReport;
use morloc_runtime_types::shown;

/// Whose text a reader is given.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum TextKind {
    /// The user's own text: located by path, line and excerpt.
    Verbatim,
    /// Text the program generated: the report names no path and quotes
    /// no text.
    Generated,
}

/// The widest excerpt line, in characters.
const EXCERPT_WIDTH: usize = 76;

/// `e` rendered against `text`, the text whose offsets it holds, read as
/// `schema`: a located report for the user's text, a plain message for
/// generated text, which callers embed in their own messages. Errors
/// other than an unrendered input error pass unchanged.
pub fn render(text: &str, schema: &Schema, e: MorlocError, kind: TextKind) -> MorlocError {
    match (e, kind) {
        (MorlocError::InputAt(a), TextKind::Verbatim) => MorlocError::Input(Box::new(report(text, schema, &a, kind))),
        (MorlocError::InputAt(a), TextKind::Generated) => {
            MorlocError::Other(report(text, schema, &a, kind).message)
        }
        (e, _) => e,
    }
}

fn report(text: &str, schema: &Schema, a: &InputAt, kind: TextKind) -> InputReport {
    let offset = floor_boundary(text, a.offset.min(text.len()));
    let found = found_at(text, offset);
    let message = if a.got { format!("{}, got {}", a.reason, found.desc) } else { a.reason.clone() };
    match kind {
        TextKind::Generated => InputReport { message, ..Default::default() },
        TextKind::Verbatim => {
            let body = text.trim_end_matches(['\n', '\r', ' ', '\t']);
            let at_end = offset >= body.len();
            let root = offset == text.len() - text.trim_start().len();
            InputReport {
                source: String::new(),
                // Unclosed containers at the end of the input have no member
                // to point at.
                path: if at_end { String::new() } else { path_text(text, offset, schema) },
                location: location(text, offset),
                message,
                // The message already describes the root value; marking
                // its first character adds nothing.
                excerpt: if root && !at_end { String::new() } else { excerpt(text, offset, found.len) },
            }
        }
    }
}

/// The largest char boundary of `text` at or below `i`.
fn floor_boundary(text: &str, mut i: usize) -> usize {
    while i > 0 && !text.is_char_boundary(i) {
        i -= 1;
    }
    i
}

// -- Path ------------------------------------------------------------------

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Seg {
    Index(usize),
    Key(String),
}

enum Open {
    List { idx: usize },
    Object { key: Option<String>, in_value: bool },
}

/// The byte just past the JSON string starting at `i`, or the text's end
/// when it is not closed.
fn string_end(s: &[u8], i: usize) -> usize {
    let mut j = i + 1;
    while j < s.len() && s[j] != b'"' {
        if s[j] == b'\\' {
            j += 1;
        }
        j += 1;
    }
    (j + 1).min(s.len())
}

/// The path from the root to the value at `offset`. The scan is tolerant:
/// the text up to `offset` need not be valid JSON. At a closing bracket
/// the path is the container's own.
pub fn path_to(text: &str, offset: usize) -> Vec<Seg> {
    let s = text.as_bytes();
    let mut open: Vec<Open> = Vec::new();
    let mut i = 0;
    while i < offset && i < s.len() {
        match s[i] {
            b'"' => {
                let end = string_end(s, i);
                if let Some(Open::Object { key, in_value: false }) = open.last_mut() {
                    let raw = &text[i..end];
                    *key = Some(serde_json::from_str::<String>(raw).unwrap_or_else(|_| raw.trim_matches('"').to_string()));
                }
                i = end;
                continue;
            }
            b'[' => open.push(Open::List { idx: 0 }),
            b'{' => open.push(Open::Object { key: None, in_value: false }),
            b']' | b'}' => {
                open.pop();
            }
            b',' => match open.last_mut() {
                Some(Open::List { idx }) => *idx += 1,
                Some(Open::Object { key, in_value }) => {
                    *key = None;
                    *in_value = false;
                }
                None => {}
            },
            b':' => {
                if let Some(Open::Object { in_value, .. }) = open.last_mut() {
                    *in_value = true;
                }
            }
            _ => {}
        }
        i += 1;
    }
    let closing = matches!(s.get(offset), Some(b']') | Some(b'}'));
    let n = open.len();
    let mut path = Vec::new();
    for (depth, o) in open.into_iter().enumerate() {
        if closing && depth + 1 == n {
            break;
        }
        match o {
            Open::List { idx } => path.push(Seg::Index(idx)),
            Open::Object { key: Some(k), in_value: true } => path.push(Seg::Key(k)),
            Open::Object { .. } => break,
        }
    }
    path
}

fn is_ident(k: &str) -> bool {
    let mut cs = k.chars();
    matches!(cs.next(), Some(c) if c.is_ascii_alphabetic() || c == '_')
        && cs.all(|c| c.is_ascii_alphanumeric() || c == '_')
}

/// A path in jq syntax: `.ages[1]`, `.[2]["a b"]`; empty for the root.
pub fn jq(path: &[Seg]) -> String {
    let mut out = String::new();
    for (i, seg) in path.iter().enumerate() {
        match seg {
            Seg::Index(n) => {
                if i == 0 {
                    out.push('.');
                }
                out.push_str(&format!("[{}]", n));
            }
            Seg::Key(k) if is_ident(k) => {
                out.push('.');
                out.push_str(k);
            }
            Seg::Key(k) => {
                if i == 0 {
                    out.push('.');
                }
                out.push_str(&format!("[{}]", serde_json::to_string(k).unwrap_or_default()));
            }
        }
    }
    out
}

/// The schema node each step of `path` reaches, and the field names that
/// list-form record steps stand for. Stops where the schema does not
/// follow the path.
fn walk_schema<'s>(schema: &'s Schema, path: &[Seg]) -> (Option<&'s Schema>, Vec<String>) {
    let res = crate::recur::Resolver::new(schema);
    let mut named = Vec::new();
    let mut node = match res.resolve(schema) {
        Ok(n) => n,
        Err(_) => return (None, named),
    };
    for seg in path {
        while node.serial_type == SerialType::Optional {
            node = match node.parameters.first().map(|p| res.resolve(p)) {
                Some(Ok(p)) => p,
                _ => return (None, named),
            };
        }
        let next = match (node.serial_type, seg) {
            (SerialType::Array, Seg::Index(_)) => node.parameters.first(),
            (SerialType::Tuple, Seg::Index(i)) => node.parameters.get(*i),
            (SerialType::Map, Seg::Index(i)) => {
                if let Some(k) = node.keys.get(*i) {
                    named.push(k.clone());
                }
                node.parameters.get(*i)
            }
            (SerialType::Map | SerialType::Variant, Seg::Key(k)) => {
                node.keys.iter().position(|x| x == k).and_then(|i| node.parameters.get(i))
            }
            _ => None,
        };
        node = match next.map(|p| res.resolve(p)) {
            Some(Ok(p)) => p,
            _ => return (None, named),
        };
    }
    (Some(node), named)
}

/// The schema node the value at `offset` is read as, when the schema
/// follows the path there.
pub fn node_at<'s>(text: &str, offset: usize, schema: &'s Schema) -> Option<&'s Schema> {
    walk_schema(schema, &path_to(text, offset)).0
}

fn path_text(text: &str, offset: usize, schema: &Schema) -> String {
    let path = path_to(text, offset);
    let shown = jq(&path);
    let (_, named) = walk_schema(schema, &path);
    match named.len() {
        0 => shown,
        1 => format!("{} (field {})", shown, named[0]),
        _ => format!("{} (fields {})", shown, named.join(" > ")),
    }
}

// -- Found -----------------------------------------------------------------

/// What was found at an offset, and how many bytes of it to mark.
pub struct Found {
    pub desc: String,
    pub len: usize,
}

fn is_delim(b: u8) -> bool {
    matches!(b, b',' | b']' | b'}' | b'[' | b'{' | b':' | b'"' | b' ' | b'\t' | b'\n' | b'\r')
}

/// The members of the container opening at `i`: each element's start for
/// a list, each key for an object. None when it does not close.
fn members(s: &[u8], i: usize) -> Option<(usize, Vec<String>)> {
    let mut depth = 0usize;
    let mut j = i;
    let mut count = 0usize;
    let mut seen_value = false;
    let mut keys = Vec::new();
    let mut expect_key = s[i] == b'{';
    while j < s.len() {
        match s[j] {
            b'"' => {
                let end = string_end(s, j);
                if depth == 1 {
                    seen_value = true;
                    if expect_key {
                        let raw = std::str::from_utf8(&s[j..end]).ok()?;
                        keys.push(serde_json::from_str::<String>(raw).unwrap_or_else(|_| raw.to_string()));
                        expect_key = false;
                    }
                }
                j = end;
                continue;
            }
            b'[' | b'{' => {
                if depth == 1 {
                    seen_value = true;
                }
                depth += 1;
            }
            b']' | b'}' => {
                depth -= 1;
                if depth == 0 {
                    if seen_value {
                        count += 1;
                    }
                    return Some((count, keys));
                }
            }
            b',' if depth == 1 => {
                count += 1;
                expect_key = s[i] == b'{';
            }
            b' ' | b'\t' | b'\n' | b'\r' | b':' => {}
            _ => {
                if depth == 1 {
                    seen_value = true;
                }
            }
        }
        j += 1;
    }
    None
}

/// A description of the token at `offset`.
pub fn found_at(text: &str, offset: usize) -> Found {
    let s = text.as_bytes();
    let rest = &text[offset..];
    let token_len = |from: usize| s[from..].iter().position(|&b| is_delim(b)).unwrap_or(s.len() - from);
    let Some(&b) = s.get(offset) else {
        return Found { desc: "the end of the input".into(), len: 0 };
    };
    match b {
        b'"' => {
            let end = string_end(s, offset);
            let raw = &text[offset + 1..end];
            let inner = if end > offset + 1 && s[end - 1] == b'"' { &raw[..raw.len() - 1] } else { raw };
            Found { desc: format!("the string {}", shown::wrapped(inner, '"')), len: end - offset }
        }
        b'[' => {
            let desc = match members(s, offset) {
                Some((0, _)) => "an empty list".to_string(),
                Some((1, _)) => "a list of 1 item".to_string(),
                Some((n, _)) => format!("a list of {} items", n),
                None => "a list".to_string(),
            };
            Found { desc, len: 1 }
        }
        b'{' => {
            let desc = match members(s, offset) {
                Some((_, keys)) if keys.is_empty() => "an empty object".to_string(),
                Some((_, keys)) => {
                    let some: Vec<String> = keys.iter().take(4).map(|k| shown::wrapped(k, '"')).collect();
                    let more = if keys.len() > 4 { ", ..." } else { "" };
                    let noun = if keys.len() == 1 { "key" } else { "keys" };
                    format!("an object with {} {}{}", noun, some.join(", "), more)
                }
                None => "an object".to_string(),
            };
            Found { desc, len: 1 }
        }
        _ => {
            let n = token_len(offset).max(1);
            let n = floor_boundary(rest, n.min(rest.len())).max(rest.chars().next().map_or(0, |c| c.len_utf8()));
            let tok = &rest[..n];
            let whole = rest.trim_end();
            if text[..offset].trim().is_empty() && whole.len() > tok.len() {
                return Found { desc: format!("the string {}", shown::quoted(whole)), len: whole.len() };
            }
            let desc = match tok {
                "true" | "false" | "null" => tok.to_string(),
                _ if tok.starts_with(|c: char| c.is_ascii_digit() || c == '-') && tok.parse::<f64>().is_ok() => {
                    format!("the number {}", shown::clipped(tok))
                }
                _ if tok.chars().all(|c| c.is_alphanumeric() || c == '_' || c == '-' || c == '.') => {
                    format!("the bare word {}", shown::quoted(tok))
                }
                _ if tok.chars().count() == 1 => format!("the character {}", shown::quoted(tok)),
                _ => format!("the text {}", shown::quoted(tok)),
            };
            Found { desc, len: n }
        }
    }
}

// -- Excerpt ---------------------------------------------------------------

fn line_bounds(text: &str, offset: usize) -> (usize, usize) {
    let start = text[..offset].rfind('\n').map_or(0, |i| i + 1);
    let mut end = text[offset..].find('\n').map_or(text.len(), |i| offset + i);
    if end > start && text.as_bytes()[end - 1] == b'\r' {
        end -= 1;
    }
    (start, end.max(offset.min(end)))
}

/// `line L, column C` (characters, from 1), or empty for one-line text.
pub fn location(text: &str, offset: usize) -> String {
    if !text.trim_end().contains('\n') {
        return String::new();
    }
    let (start, _) = line_bounds(text, offset);
    let line = text[..offset].matches('\n').count() + 1;
    let col = text[start..offset].chars().count() + 1;
    format!("line {}, column {}", line, col)
}

/// The line holding `offset`, clipped to [`EXCERPT_WIDTH`], with `^` under
/// the `len` bytes there.
pub fn excerpt(text: &str, offset: usize, len: usize) -> String {
    let (start, end) = line_bounds(text, offset);
    let offset = offset.min(end.max(start));
    let line: Vec<char> = text[start..end].chars().map(|c| match c {
        '\t' => ' ',
        _ if c.is_control() => '?',
        _ => c,
    }).collect();
    let col = text[start..offset].chars().count();
    let tok_end = floor_boundary(text, (offset + len).min(end));
    let mut width = text[offset..tok_end.max(offset)].chars().count().max(1);
    let (lo, hi) = if line.len() <= EXCERPT_WIDTH {
        (0, line.len())
    } else {
        let lo = col.saturating_sub(EXCERPT_WIDTH / 3).min(line.len().saturating_sub(EXCERPT_WIDTH));
        (lo, (lo + EXCERPT_WIDTH).min(line.len()))
    };
    let head = if lo > 0 { "..." } else { "" };
    let tail = if hi < line.len() { "..." } else { "" };
    let shown: String = line[lo..hi].iter().collect();
    let caret_col = head.len() + col - lo;
    width = width.min((hi + 1).saturating_sub(col).max(1));
    let shown_line = format!("{}{}{}", head, shown, tail);
    if shown_line.trim().is_empty() && col >= line.len() {
        return format!("{}\n{}^", shown_line.trim_end(), " ".repeat(caret_col));
    }
    format!("{}\n{}{}", shown_line, " ".repeat(caret_col), "^".repeat(width))
}

// -- Expected --------------------------------------------------------------

/// What a value of `schema` looks like, in words: `an integer from 0 to
/// 255`, `a list of 3 items`, `one of Red, Green, Blue`.
pub fn describe(schema: &Schema) -> String {
    let res = crate::recur::Resolver::new(schema);
    describe_in(&res, schema, 0)
}

fn describe_in(res: &crate::recur::Resolver<'_>, schema: &Schema, depth: usize) -> String {
    let s = match res.resolve(schema) {
        Ok(s) => s,
        Err(_) => return "a value".into(),
    };
    let n = s.parameters.len();
    match s.serial_type {
        SerialType::Nil => "null".into(),
        SerialType::Bool => "true or false".into(),
        SerialType::Sint8 => "an integer from -128 to 127".into(),
        SerialType::Sint16 => "an integer from -32768 to 32767".into(),
        SerialType::Sint32 => "an integer from -2147483648 to 2147483647".into(),
        SerialType::Uint8 => "an integer from 0 to 255".into(),
        SerialType::Uint16 => "an integer from 0 to 65535".into(),
        SerialType::Uint32 => "an integer from 0 to 4294967295".into(),
        SerialType::Sint64 => "a 64-bit integer".into(),
        SerialType::Uint64 => "a non-negative 64-bit integer".into(),
        SerialType::Int => "an integer".into(),
        SerialType::Float32 | SerialType::Float64 => "a number".into(),
        SerialType::String => "a string".into(),
        SerialType::IFile | SerialType::OStream | SerialType::IStream => "a file path, as a string".into(),
        SerialType::Enum => format!("one of {}", s.keys.join(", ")),
        SerialType::Variant => format!("one of {}", s.keys.join(", ")),
        SerialType::Alphabet => format!("one symbol of {}", s.alphabet_shown().join("")),
        SerialType::Array => {
            let es = s.parameters.first();
            match (es.map(|e| e.serial_type), s.array_dim()) {
                (Some(SerialType::Uint8), Some(d)) => format!("a list of exactly {} bytes or a base64 string", d),
                (Some(SerialType::Uint8), None) => "a list of bytes or a base64 string".into(),
                (Some(SerialType::Alphabet), Some(d)) => {
                    format!("a string of exactly {} symbols of {}", d, es.map(|e| e.alphabet_shown().join("")).unwrap_or_default())
                }
                (Some(SerialType::Alphabet), None) => {
                    format!("a string of symbols of {}", es.map(|e| e.alphabet_shown().join("")).unwrap_or_default())
                }
                (_, Some(1)) => "a list of exactly 1 item".into(),
                (_, Some(d)) => format!("a list of exactly {} items", d),
                (_, None) => "a list".into(),
            }
        }
        SerialType::Tuple => match n {
            1 => "a list of 1 item".into(),
            _ => format!("a list of {} items", n),
        },
        SerialType::Map => format!("a record with fields {}", s.keys.join(", ")),
        SerialType::Optional => match s.parameters.first() {
            Some(p) if depth < 8 => format!("{} or null", describe_in(res, p, depth + 1)),
            _ => "a value or null".into(),
        },
        SerialType::Table => "a table".into(),
        SerialType::Recur => "a value".into(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use morloc_runtime_types::schema::parse_schema;

    fn at(text: &str, needle: &str) -> usize {
        text.find(needle).expect("needle in text")
    }

    #[test]
    fn path_through_lists_and_objects() {
        let t = r#"[[1,[1.0,2]],[2,[3,"x"]]]"#;
        assert_eq!(jq(&path_to(t, at(t, "\"x\""))), ".[1][1][1]");
        let t = r#"{"name":"a","ages":[1,"2"],"tags":[]}"#;
        assert_eq!(jq(&path_to(t, at(t, "\"2\""))), ".ages[1]");
        assert_eq!(jq(&path_to(t, 0)), "");
    }

    #[test]
    fn a_closing_bracket_is_its_container() {
        let t = r#"{"a":{"b":1}}"#;
        let close = t.rfind("}}").unwrap();
        assert_eq!(jq(&path_to(t, close)), ".a");
        assert_eq!(jq(&path_to(t, close + 1)), "");
    }

    #[test]
    fn a_key_offset_is_its_object() {
        let t = r#"{"a":{"b":1,"b":2}}"#;
        let second = t.rfind("\"b\"").unwrap();
        assert_eq!(jq(&path_to(t, second)), ".a");
    }

    #[test]
    fn odd_keys_and_escapes() {
        let t = r#"{"a b":{"x\"y":[0,true]}}"#;
        assert_eq!(jq(&path_to(t, at(t, "true"))), r#".["a b"]["x\"y"][1]"#);
    }

    #[test]
    fn the_scan_tolerates_invalid_text() {
        let t = "[1, [2, abc]]";
        assert_eq!(jq(&path_to(t, at(t, "abc"))), ".[1][1]");
        let t = "{'a': 1}";
        assert_eq!(jq(&path_to(t, 1)), "");
    }

    #[test]
    fn list_form_records_name_their_fields() {
        let s = parse_schema("m34names4agesaj4tagsat2sb").unwrap();
        let t = r#"["a",[1],[["t",1]]]"#;
        assert_eq!(path_text(t, t.rfind('1').unwrap(), &s), ".[2][0][1] (field tags)");
        let t = r#"{"ages":[1,"x"]}"#;
        assert_eq!(path_text(t, at(t, "\"x\""), &s), ".ages[1]");
    }

    #[test]
    fn found_describes_each_token() {
        let d = |t: &str, i: usize| found_at(t, i).desc;
        assert_eq!(d("ggg", 0), "the bare word 'ggg'");
        assert_eq!(d(r#"[3,"x"]"#, 3), "the string \"x\"");
        assert_eq!(d("3.5", 0), "the number 3.5");
        assert_eq!(d("[1,[2,3],4]", 0), "a list of 3 items");
        assert_eq!(d("[]", 0), "an empty list");
        assert_eq!(d(r#"{"a":1,"b":[2]}"#, 0), "an object with keys \"a\", \"b\"");
        assert_eq!(d("null", 0), "null");
        assert_eq!(d("[1,", 3), "the end of the input");
        assert_eq!(d("'a'", 0), "the text \"'a'\"");
        assert_eq!(d("]", 0), "the character ']'");
    }

    #[test]
    fn found_clips_and_escapes_long_or_odd_text() {
        let d = |t: &str| found_at(t, 0).desc;
        let long = "a".repeat(200);
        let clip = "a".repeat(37);
        assert_eq!(d(&long), format!("the bare word '{clip}...' (200 characters)"));
        assert_eq!(d(&format!("\"{long}\"")), format!("the string \"{clip}...\" (200 characters)"));
        assert_eq!(d(&format!("[1,\"{long}\"]")[3..]), format!("the string \"{clip}...\" (200 characters)"));
        assert_eq!(d(&format!("{{\"{long}\":1}}")), format!("an object with key \"{clip}...\" (200 characters)"));
        assert_eq!(d(&format!("1{}", "0".repeat(100))), format!("the number 1{}...", "0".repeat(36)));
        assert_eq!(d("ab\u{7}c"), "the text 'ab\\u{7}c'");
        assert_eq!(d("ab\u{1b}[31m"), "the string 'ab\\u{1b}[31m'");
        assert_eq!(found_at("[ab\u{1b}[31m]", 1).desc, "the text 'ab\\u{1b}'");
        assert_eq!(d("\"a\u{1b}b\""), "the string \"a\\u{1b}b\"");
    }

    #[test]
    fn a_root_word_followed_by_more_text_is_shown_whole() {
        let d = |t: &str, i: usize| found_at(t, i).desc;
        assert_eq!(d("rather warm", 0), "the string 'rather warm'");
        assert_eq!(d("  rather warm \n", 2), "the string 'rather warm'");
        assert_eq!(d("[1,rather warm]", 3), "the bare word 'rather'");
        assert_eq!(d("rather", 0), "the bare word 'rather'");
    }

    #[test]
    fn excerpt_hides_control_characters() {
        let t = "[1,\u{1b}[31mx,\u{7}]";
        let i = at(t, "x");
        assert_eq!(excerpt(t, i, 1), format!("[1,?[31mx,?]\n{}^", " ".repeat(i)));
    }

    #[test]
    fn excerpt_marks_the_token() {
        let t = r#"[[1,[1.0,2]],[2,[3,"x"]]]"#;
        let i = at(t, "\"x\"");
        assert_eq!(excerpt(t, i, 3), format!("{}\n{}^^^", t, " ".repeat(i)));
    }

    #[test]
    fn excerpt_counts_characters_not_bytes() {
        let t = "[\"\u{e9}\u{e9}\", x]";
        let i = at(t, "x");
        assert_eq!(excerpt(t, i, 1), format!("{}\n{}^", t, " ".repeat(7)));
    }

    #[test]
    fn excerpt_and_location_on_a_later_line() {
        let t = "{\r\n  \"a\": [1, \"x\"]\r\n}\r\n";
        let i = at(t, "\"x\"");
        assert_eq!(location(t, i), "line 2, column 12");
        assert_eq!(excerpt(t, i, 3), "  \"a\": [1, \"x\"]\n           ^^^");
        assert_eq!(location("[1, x]\n", 4), "");
    }

    #[test]
    fn a_long_line_is_clipped_around_the_token() {
        let t = format!("[{}\"x\"]", "1,".repeat(100));
        let i = at(&t, "\"x\"");
        let e = excerpt(&t, i, 3);
        let mut lines = e.lines();
        let shown = lines.next().unwrap();
        let caret = lines.next().unwrap();
        assert!(shown.starts_with("...") && shown.chars().count() <= EXCERPT_WIDTH + 6, "{shown}");
        let c = caret.find('^').unwrap();
        assert_eq!(&shown[c..c + 3], "\"x\"");
    }

    #[test]
    fn the_end_of_the_input_is_marked_after_the_last_character() {
        let t = "[1, [2]";
        let e = excerpt(t, t.len(), 0);
        assert_eq!(e, format!("{}\n{}^", t, " ".repeat(t.len())));
    }

    #[test]
    fn describe_names_kinds_and_bounds() {
        let d = |s: &str| describe(&parse_schema(s).unwrap());
        assert_eq!(d("u1"), "an integer from 0 to 255");
        assert_eq!(d("j"), "an integer");
        assert_eq!(d("f8"), "a number");
        assert_eq!(d("aj"), "a list");
        assert_eq!(d("t2jaf8"), "a list of 2 items");
        assert_eq!(d("?j"), "an integer or null");
        assert_eq!(d("m34names4agesaj4tagsat2sb"), "a record with fields name, ages, tags");
    }

    #[test]
    fn rendering_a_generated_text_names_no_path() {
        let s = parse_schema("aj").unwrap();
        let e = render("[1,\"x\"]", &s, MorlocError::input_got(3, "expected an integer"), TextKind::Generated);
        match e {
            MorlocError::Other(m) => assert_eq!(m, "expected an integer, got the string \"x\""),
            other => panic!("{other}"),
        }
    }
}
