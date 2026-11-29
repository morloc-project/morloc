use std::ffi::{CStr, CString};

use crate::json::{read_json_with_schema, voidstar_to_json_string};
use crate::schema::parse_schema;

/// Every character class the escaper distinguishes, except U+0000, which a
/// `Str` cannot hold. Paired with the JSON text every writer must produce.
fn battery() -> (String, String) {
    let mut s = String::new();
    for c in 1u8..0x20 {
        s.push(char::from(c));
    }
    s.push_str("\"\\/\u{7f}\u{e9}\u{20ac}\u{1d11e}");
    let expected = concat!(
        "\"\\u0001\\u0002\\u0003\\u0004\\u0005\\u0006\\u0007\\b\\t\\n\\u000b\\f\\r",
        "\\u000e\\u000f\\u0010\\u0011\\u0012\\u0013\\u0014\\u0015\\u0016\\u0017",
        "\\u0018\\u0019\\u001a\\u001b\\u001c\\u001d\\u001e\\u001f",
        "\\\"\\\\/\u{7f}\u{e9}\u{20ac}\u{1d11e}\""
    );
    (s, expected.to_string())
}

fn value_writer(s: &str) -> String {
    let schema = parse_schema("s").unwrap();
    let p = read_json_with_schema(&serde_json::to_string(s).unwrap(), &schema).unwrap();
    voidstar_to_json_string(p, &schema).unwrap()
}

fn value_writer_float(f: f64) -> String {
    let schema = parse_schema("f8").unwrap();
    let text = if f.is_finite() { serde_json::to_string(&f).unwrap() } else { float_token(f) };
    let p = read_json_with_schema(&text, &schema).unwrap();
    voidstar_to_json_string(p, &schema).unwrap()
}

fn float_token(f: f64) -> String {
    let t = if f.is_nan() { "nan" } else if f > 0.0 { "inf" } else { "-inf" };
    format!("\"{}\"", t)
}

fn table_cell(s: &str) -> String {
    let col = arrow_array::StringArray::from(vec![s]);
    let mut out = String::new();
    crate::arrow_ffi::json_cell(&col, 0, &mut out);
    out
}

fn table_cell_float(f: f64) -> String {
    let col = arrow_array::Float64Array::from(vec![f]);
    let mut out = String::new();
    crate::arrow_ffi::json_cell(&col, 0, &mut out);
    out
}

fn delimited_cell(s: &str) -> String {
    let ct = crate::delimited::ColType { ty: crate::delimited::CellType::Str, optional: false };
    let mut out = String::new();
    crate::delimited::push_json(&mut out, &crate::delimited::Value::Str(s.into()), &ct);
    out
}

fn delimited_cell_float(f: f64) -> String {
    let ct = crate::delimited::ColType { ty: crate::delimited::CellType::F64, optional: false };
    let mut out = String::new();
    crate::delimited::push_json(&mut out, &crate::delimited::Value::F64(f), &ct);
    out
}

/// `{key: value}` from the JSON builder, split back into its two strings.
fn json_buf_pair(s: &str) -> (String, String) {
    use crate::json_ffi::*;
    let c = CString::new(s).unwrap();
    let text = unsafe {
        let jb = json_buf_new();
        json_write_obj_start(jb);
        json_write_key(jb, c.as_ptr());
        json_write_string(jb, c.as_ptr());
        json_write_obj_end(jb);
        let out = json_buf_finish(jb);
        let text = CStr::from_ptr(out).to_str().unwrap().to_string();
        libc::free(out.cast());
        text
    };
    let body = text.strip_prefix('{').and_then(|t| t.strip_suffix('}')).unwrap();
    let half = (body.len() - 1) / 2;
    assert_eq!(&body[half..half + 1], ":", "{}", text);
    (body[..half].to_string(), body[half + 1..].to_string())
}

#[test]
fn every_json_writer_escapes_a_string_the_same_way() {
    let _shm = crate::init_test_shm();
    let (s, expected) = battery();
    let (key, val) = json_buf_pair(&s);
    let paths = [
        ("serde_json", serde_json::to_string(&s).unwrap()),
        ("json.rs value writer", value_writer(&s)),
        ("arrow table cell", table_cell(&s)),
        ("delimited JSON cell", delimited_cell(&s)),
        ("json_write_key", key),
        ("json_write_string", val),
    ];
    for (name, got) in paths {
        assert_eq!(got, expected, "{}", name);
    }
}

fn table_cell_f32(f: f32) -> String {
    let col = arrow_array::Float32Array::from(vec![f]);
    let mut out = String::new();
    crate::arrow_ffi::json_cell(&col, 0, &mut out);
    out
}

fn delimited_cell_f32(f: f32) -> String {
    let ct = crate::delimited::ColType { ty: crate::delimited::CellType::F32, optional: false };
    let mut out = String::new();
    crate::delimited::push_json(&mut out, &crate::delimited::Value::F32(f), &ct);
    out
}

fn float_cell(f: f64, single: bool) -> String {
    let mut out = Vec::new();
    crate::delimited::push_float_cell(&mut out, f, single);
    String::from_utf8(out).unwrap()
}

#[test]
fn every_writer_writes_an_f32_the_same_way() {
    for (f, json, cell) in [(0.1f32, "0.1", "0.1"), (f32::NAN, "\"nan\"", "nan"), (f32::NEG_INFINITY, "\"-inf\"", "-inf")] {
        assert_eq!(table_cell_f32(f), json, "arrow table cell for {}", f);
        assert_eq!(delimited_cell_f32(f), json, "delimited JSON cell for {}", f);
        assert_eq!(float_cell(f64::from(f), true), cell, "delimited text cell for {}", f);
    }
    assert_eq!(float_cell(f64::INFINITY, false), "inf");
}

#[test]
fn every_json_writer_writes_a_float_the_same_way() {
    let _shm = crate::init_test_shm();
    let cases = [
        (f64::NAN, "\"nan\""),
        (f64::INFINITY, "\"inf\""),
        (f64::NEG_INFINITY, "\"-inf\""),
        (0.1, "0.1"),
        (-2.5e-300, "-2.5e-300"),
        (1e300, "1e+300"),
        (0.0, "0"),
    ];
    for (f, expected) in cases {
        for (name, got) in [
            ("json.rs value writer", value_writer_float(f)),
            ("arrow table cell", table_cell_float(f)),
            ("delimited JSON cell", delimited_cell_float(f)),
        ] {
            assert_eq!(got, expected, "{} for {}", name, f);
        }
    }
}
