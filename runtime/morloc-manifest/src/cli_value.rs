//! How the command line reads an argument's text, as data: the shape
//! directives of a manifest argument, the text rewrites applied before a
//! value is parsed, and the codes the runtime's shaped parser takes.

use crate::{Arg, Check, FormAtom, SourceAtom};
use morloc_runtime_types::schema::{Schema, SerialType};
use morloc_runtime_types::json_text;

/// CLI-shape directives pulled out of a manifest arg.
#[derive(Debug, Clone)]
pub struct ArgShape<'a> {
    pub source: SourceAtom,
    pub form: FormAtom,
    pub checks: &'a [Check],
    pub list_source: SourceAtom,
    pub list_form: FormAtom,
    pub list_checks: &'a [Check],
}

impl<'a> ArgShape<'a> {
    /// Extract the shape view from a manifest arg, returning `None` for
    /// variants (Flag, Group, Alt) that have no shape vocabulary.
    pub fn from_arg(arg: &'a Arg) -> Option<ArgShape<'a>> {
        match arg {
            Arg::Positional { source, form, checks, list_source, list_form, list_checks, .. } |
            Arg::Optional   { source, form, checks, list_source, list_form, list_checks, .. } => {
                Some(ArgShape {
                    source: *source,
                    form: *form,
                    checks: checks.as_slice(),
                    list_source: *list_source,
                    list_form: *list_form,
                    list_checks: list_checks.as_slice(),
                })
            }
            Arg::Flag { .. } | Arg::Group { .. } | Arg::Alt { .. } => None,
        }
    }

    pub fn is_default(&self) -> bool {
        self.source == SourceAtom::Auto
            && self.form == FormAtom::Auto
            && self.checks.is_empty()
            && self.list_source == SourceAtom::Inline
            && self.list_form == FormAtom::Auto
            && self.list_checks.is_empty()
    }
}

/// A `Float32` or `Float64`, looking through one optional: the types whose
/// argv may spell an IEEE 754 special (`inf`, `-inf`, `nan`).
pub fn is_float_scalar(schema: &Schema) -> bool {
    let s = if schema.serial_type == SerialType::Optional {
        match schema.parameters.first() {
            Some(inner) => inner,
            None => return false,
        }
    } else {
        schema
    };
    s.serial_type == SerialType::Float32 || s.serial_type == SerialType::Float64
}

/// The alphabet whose symbols an argv token at `schema` spells, or `None`:
/// an alphabet value or a list of one, looking through one optional
/// (CLI-22).
pub fn symbol_alphabet(schema: &Schema) -> Option<&Schema> {
    let s = if schema.serial_type == SerialType::Optional { schema.parameters.first()? } else { schema };
    match s.serial_type {
        SerialType::Alphabet => Some(s),
        SerialType::Array => s.parameters.first().filter(|e| e.serial_type == SerialType::Alphabet),
        SerialType::Nil | SerialType::Bool | SerialType::Sint8 | SerialType::Sint16 | SerialType::Sint32
        | SerialType::Sint64 | SerialType::Uint8 | SerialType::Uint16 | SerialType::Uint32 | SerialType::Uint64
        | SerialType::Float32 | SerialType::Float64 | SerialType::String | SerialType::Tuple | SerialType::Map
        | SerialType::Optional | SerialType::Int | SerialType::Table | SerialType::Recur | SerialType::IFile
        | SerialType::OStream | SerialType::IStream | SerialType::Variant | SerialType::Enum => None,
    }
}

/// The JSON an argv token at `schema` stands for when the token is the
/// symbols themselves (CLI-22): the token as a JSON string, never a path
/// or stdin. At an optional, `null` is null unless the optional holds a
/// sequence and every one of `n`, `u` and `l` is a symbol. `None` when
/// `schema` is no symbol position.
pub fn symbol_token_json(tok: &str, schema: &Schema) -> Option<String> {
    let alphabet = symbol_alphabet(schema)?;
    let sequence = schema.parameters.first().is_some_and(|p| p.serial_type == SerialType::Array);
    let null_is_symbols = sequence && b"nul".iter().all(|&b| alphabet.alphabet_has(b));
    if schema.serial_type == SerialType::Optional && tok == "null" && !null_is_symbols {
        return Some("null".to_string());
    }
    Some(json_text::json_string(tok))
}

/// The JSON an argv token, a list line or a file's text stands for at a
/// text position (CLI-1): at `Str` the text itself; at `?Str` null for
/// `null`, the string a complete JSON string writes, and the text itself for
/// anything else. `None` when `schema` is neither.
pub fn text_token_json(tok: &str, schema: &Schema) -> Option<String> {
    let optional = schema.serial_type == SerialType::Optional;
    let s = if optional { schema.parameters.first()? } else { schema };
    if s.serial_type != SerialType::String {
        return None;
    }
    let t = tok.trim();
    if optional && (t == "null" || (t.starts_with('"') && serde_json::from_str::<String>(t).is_ok())) {
        return Some(t.to_string());
    }
    Some(json_text::json_string(tok))
}

/// A list whose elements satisfy [`is_float_scalar`].
pub fn is_float_list(schema: &Schema) -> bool {
    schema.serial_type == SerialType::Array && schema.parameters.first().is_some_and(is_float_scalar)
}

/// The JSON-quoted form (`"inf"`, `"-inf"`, `"nan"`) of an argv IEEE 754
/// special, or `None`. One leading backslash is dropped, so `\-inf` spells
/// `-inf` without being read as a flag.
pub fn maybe_float_special_to_json(argv: &str) -> Option<String> {
    let trimmed = argv.trim();
    let stripped = trimmed.strip_prefix('\\').unwrap_or(trimmed);
    let json = json_text::parse_nonfinite(stripped).and_then(json_text::nonfinite_json)?;
    Some(json.to_string())
}

/// The `(source_code, form_code)` pair for the runtime's shaped parser, or
/// `None` when the value is parsed unshaped, under a default shape.
pub fn shaped_dispatch_codes(shape: &ArgShape) -> Option<(u8, u8)> {
    if shape.is_default() {
        return None;
    }
    Some((shape.source as u8, shape.form as u8))
}

/// The per-element shape of an ArgShape as the JSON the runtime's
/// `parse_cli_data_argument_shaped` takes, or `None` when every
/// per-element field is at its default.
pub fn build_list_config_json(shape: &ArgShape) -> Option<String> {
    let list_source_is_default = shape.list_source == SourceAtom::Inline;
    let list_form_is_default = shape.list_form == FormAtom::Auto;
    if list_source_is_default && list_form_is_default && shape.list_checks.is_empty() {
        return None;
    }
    let source_str = source_atom_name(shape.list_source);
    let form_str = form_atom_name(shape.list_form);
    let checks_parts: Vec<String> = shape
        .list_checks
        .iter()
        .map(|c| match c {
            Check::Path(p) => format!(
                "{{\"kind\":\"path\",\"value\":{}}}",
                serde_json::to_string(p).unwrap_or_else(|_| "\"\"".to_string())
            ),
        })
        .collect();
    Some(format!(
        "{{\"source\":\"{}\",\"form\":\"{}\",\"checks\":[{}]}}",
        source_str,
        form_str,
        checks_parts.join(",")
    ))
}

pub fn source_atom_name(atom: SourceAtom) -> &'static str {
    match atom {
        SourceAtom::Auto => "auto",
        SourceAtom::Inline => "inline",
        SourceAtom::File => "file",
    }
}

pub fn form_atom_name(atom: FormAtom) -> &'static str {
    match atom {
        FormAtom::Auto => "auto",
        FormAtom::Packet => "packet",
        FormAtom::Bytes => "bytes",
        FormAtom::List => "list",
        FormAtom::BytesOnly => "bytes-only",
        FormAtom::Table => "table",
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn an_alphabet_token_is_its_symbols() {
        let p = |t: &str| morloc_runtime_types::schema::parse_schema(t).unwrap();
        assert_eq!(symbol_token_json("-AC", &p("aA4ACGT")).as_deref(), Some("\"-AC\""));
        assert_eq!(symbol_token_json("G", &p("A4ACGT")).as_deref(), Some("\"G\""));
        assert_eq!(symbol_token_json("null", &p("?aA4ACGT")).as_deref(), Some("null"));
        assert_eq!(symbol_token_json("null", &p("?aA3lnu")).as_deref(), Some("\"null\""));
        assert_eq!(symbol_token_json("null", &p("?A3lnu")).as_deref(), Some("null"));
        assert_eq!(symbol_token_json("null", &p("aA4ACGT")).as_deref(), Some("\"null\""));
        assert_eq!(symbol_token_json("x", &p("au1")), None);
        assert_eq!(symbol_token_json("x", &p("aaA4ACGT")), None);
    }

    #[test]
    fn every_shape_code_names_one_atom() {
        use crate::{FormAtom, SourceAtom};
        for (a, c) in [(SourceAtom::Auto, 0), (SourceAtom::Inline, 1), (SourceAtom::File, 2)] {
            assert_eq!((a as u8, SourceAtom::from_code(c)), (c, Some(a)));
        }
        let forms = [
            (FormAtom::Auto, 0),
            (FormAtom::Packet, 1),
            (FormAtom::Bytes, 2),
            (FormAtom::List, 3),
            (FormAtom::BytesOnly, 4),
            (FormAtom::Table, 5),
        ];
        for (a, c) in forms {
            assert_eq!((a as u8, FormAtom::from_code(c)), (c, Some(a)));
        }
        assert_eq!((SourceAtom::from_code(3), FormAtom::from_code(6)), (None, None));
    }

    #[test]
    fn schemas_and_float_specials_are_read_as_the_command_line_reads_them() {
        use morloc_runtime_types::schema::parse_schema;
        let p = |s: &str| parse_schema(s).unwrap();
        assert!(is_float_scalar(&p("f8")));
        assert!(is_float_scalar(&p("?<double>f8")));
        assert!(is_float_scalar(&p("<opt>?f4")));
        assert!(is_float_scalar(&p("<units::q<double>>f8")));
        assert!(!is_float_scalar(&p("af8")));
        assert!(!is_float_scalar(&p("i8")));
        assert!(is_float_list(&p("af8")));
        assert!(is_float_list(&p("a:3f4")));
        assert!(is_float_list(&p("<std::vector<$1>>a<double>f8")));
        assert!(is_float_list(&p("a?f8")));
        assert!(!is_float_list(&p("<std::map<$1,$2>>at2sj")));
        assert!(!is_float_list(&p("f8")));
        assert_eq!(maybe_float_special_to_json("\\-inf").as_deref(), Some("\"-inf\""));
        assert_eq!(maybe_float_special_to_json("1.5"), None);
    }

    /// CLI-1: `Str` is the token as written; `?Str` reads `null` and a
    /// complete JSON string, and takes anything else as written.
    #[test]
    fn a_text_token_is_its_text_and_an_optional_one_may_be_null_or_quoted() {
        let p = |s: &str| morloc_runtime_types::schema::parse_schema(s).unwrap();
        let read = |tok: &str, s: &str| text_token_json(tok, &p(s));
        for tok in ["null", "a b", "", "\"a\"", "-"] {
            assert_eq!(read(tok, "s"), Some(json_text::json_string(tok)), "{tok}");
        }
        for (tok, want) in [
            ("null", "null"), (" null ", "null"), ("\"null\"", "\"null\""), ("\"a\\tb\"", "\"a\\tb\""),
            ("abc", "\"abc\""), ("", "\"\""), ("\"open", "\"\\\"open\""), ("\"a\" b", "\"\\\"a\\\" b\""),
            ("nullable", "\"nullable\""),
        ] {
            assert_eq!(read(tok, "?s").as_deref(), Some(want), "{tok}");
        }
        assert_eq!(read("x", "i4"), None);
        assert_eq!(read("x", "?i4"), None);
    }
}
