//! JSON string escaping, RFC 8259 minimal (model/language/interfaces.md
//! IFACE-9), and the spellings of non-finite floats. Every hand-built JSON
//! writer in the runtime escapes through here; sites that build JSON with
//! serde_json (cli.rs, arrow_ipc_reader.rs, manifest cli_value.rs, nexus
//! file.rs `json_quote`, the daemon envelope) escape the same way.

use std::convert::Infallible;

/// Where escaped text goes. Every piece is valid UTF-8.
pub trait TextSink {
    fn put(&mut self, s: &str);
}

impl TextSink for String {
    #[inline]
    fn put(&mut self, s: &str) {
        self.push_str(s);
    }
}

impl TextSink for Vec<u8> {
    #[inline]
    fn put(&mut self, s: &str) {
        self.extend_from_slice(s.as_bytes());
    }
}

const CONTROL: [&str; 32] = [
    "\\u0000", "\\u0001", "\\u0002", "\\u0003", "\\u0004", "\\u0005", "\\u0006", "\\u0007",
    "\\b", "\\t", "\\n", "\\u000b", "\\f", "\\r", "\\u000e", "\\u000f",
    "\\u0010", "\\u0011", "\\u0012", "\\u0013", "\\u0014", "\\u0015", "\\u0016", "\\u0017",
    "\\u0018", "\\u0019", "\\u001a", "\\u001b", "\\u001c", "\\u001d", "\\u001e", "\\u001f",
];

/// The body of `s` as a JSON string, without its quotes, passed to `emit`
/// as runs of `s` that need no escape and the escapes between them.
#[inline]
pub fn escape_pieces<E>(s: &str, mut emit: impl FnMut(&str) -> Result<(), E>) -> Result<(), E> {
    let bytes = s.as_bytes();
    let mut start = 0;
    for (i, &b) in bytes.iter().enumerate() {
        let esc = match b {
            b'"' => "\\\"",
            b'\\' => "\\\\",
            0x00..=0x1f => CONTROL[usize::from(b)],
            _ => continue,
        };
        if start < i {
            emit(&s[start..i])?;
        }
        emit(esc)?;
        start = i + 1;
    }
    if start < bytes.len() {
        emit(&s[start..])?;
    }
    Ok(())
}

/// Append the body of `s` as a JSON string, without its quotes.
#[inline]
pub fn push_json_body<S: TextSink + ?Sized>(out: &mut S, s: &str) {
    let r: Result<(), Infallible> = escape_pieces(s, |p| {
        out.put(p);
        Ok(())
    });
    let Ok(()) = r;
}

/// Append `s` as a quoted JSON string.
#[inline]
pub fn push_json_string<S: TextSink + ?Sized>(out: &mut S, s: &str) {
    out.put("\"");
    push_json_body(out, s);
    out.put("\"");
}

/// `s` as a quoted JSON string.
pub fn json_string(s: &str) -> String {
    let mut out = String::with_capacity(s.len() + 2);
    push_json_string(&mut out, s);
    out
}

/// Write `s` as a quoted JSON string.
#[inline]
pub fn write_json_string<W: std::io::Write + ?Sized>(w: &mut W, s: &str) -> std::io::Result<()> {
    w.write_all(b"\"")?;
    escape_pieces(s, |p| w.write_all(p.as_bytes()))?;
    w.write_all(b"\"")
}

/// The bytes the body of `s` takes as a JSON string.
pub fn json_body_len(s: &str) -> usize {
    let mut n = 0;
    let r: Result<(), Infallible> = escape_pieces(s, |p| {
        n += p.len();
        Ok(())
    });
    let Ok(()) = r;
    n
}

/// Each non-finite float and its JSON text, a JSON string.
const NONFINITE: [(&str, f64); 3] = [
    ("\"nan\"", f64::NAN),
    ("\"inf\"", f64::INFINITY),
    ("\"-inf\"", f64::NEG_INFINITY),
];

fn unquote(q: &'static str) -> &'static str {
    &q[1..q.len() - 1]
}

/// The JSON text of a non-finite float, quotes included; `None` when `f`
/// is finite.
#[inline]
pub fn nonfinite_json(f: f64) -> Option<&'static str> {
    if f.is_finite() {
        return None;
    }
    NONFINITE
        .iter()
        .find(|(_, v)| (v.is_nan() && f.is_nan()) || *v == f)
        .map(|(q, _)| *q)
}

/// The bare token of a non-finite float (`nan`, `inf`, `-inf`), as a
/// delimited cell or an argument spells it.
pub fn nonfinite_token(f: f64) -> Option<&'static str> {
    nonfinite_json(f).map(unquote)
}

/// The non-finite float a bare token names.
pub fn parse_nonfinite(t: &str) -> Option<f64> {
    NONFINITE.iter().find(|(q, _)| unquote(q) == t).map(|(_, v)| *v)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn every_ascii_and_a_multibyte_char_escape_minimally() {
        for b in 0u8..0x80 {
            let c = char::from(b);
            let expected = match c {
                '"' => "\\\"".to_string(),
                '\\' => "\\\\".to_string(),
                '\u{8}' => "\\b".to_string(),
                '\u{c}' => "\\f".to_string(),
                '\n' => "\\n".to_string(),
                '\r' => "\\r".to_string(),
                '\t' => "\\t".to_string(),
                c if (c as u32) < 0x20 => format!("\\u{:04x}", c as u32),
                c => c.to_string(),
            };
            let s = c.to_string();
            assert_eq!(json_string(&s), format!("\"{}\"", expected), "byte {:#04x}", b);
            assert_eq!(json_string(&s), serde_json::to_string(&s).unwrap(), "byte {:#04x}", b);
            assert_eq!(json_body_len(&s), expected.len());
        }
        assert_eq!(json_string("/"), "\"/\"");
        assert_eq!(json_string("\u{7f}"), "\"\u{7f}\"");
        let s = "a\u{e9}\"\u{20ac}\n\u{1d11e}\u{1}z";
        let expected = "\"a\u{e9}\\\"\u{20ac}\\n\u{1d11e}\\u0001z\"";
        assert_eq!(json_string(s), expected);
        let mut v: Vec<u8> = Vec::new();
        push_json_string(&mut v, s);
        assert_eq!(v, expected.as_bytes());
        let mut w: Vec<u8> = Vec::new();
        write_json_string(&mut w, s).unwrap();
        assert_eq!(w, expected.as_bytes());
        assert_eq!(json_body_len(s), expected.len() - 2);
        assert_eq!(json_string(""), "\"\"");
    }

    #[test]
    fn non_finite_floats_read_back_as_written() {
        assert_eq!(nonfinite_json(f64::NAN), Some("\"nan\""));
        assert_eq!(nonfinite_json(-f64::NAN), Some("\"nan\""));
        assert_eq!(nonfinite_json(f64::INFINITY), Some("\"inf\""));
        assert_eq!(nonfinite_json(f64::NEG_INFINITY), Some("\"-inf\""));
        assert_eq!(nonfinite_json(0.0), None);
        assert_eq!(nonfinite_json(f64::MAX), None);
        for f in [f64::NAN, f64::INFINITY, f64::NEG_INFINITY] {
            let back = parse_nonfinite(nonfinite_token(f).unwrap()).unwrap();
            assert!(back == f || (back.is_nan() && f.is_nan()));
        }
        for t in ["NaN", "Infinity", "+inf", "\"nan\"", "", "1"] {
            assert_eq!(parse_nonfinite(t), None, "{}", t);
        }
    }
}
