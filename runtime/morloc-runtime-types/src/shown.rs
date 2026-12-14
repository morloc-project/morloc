//! User text quoted inside a message: clipped to a readable length, with
//! characters that would be invisible or would drive the terminal escaped.

/// The most characters of user text a message shows.
pub const MAX_CHARS: usize = 40;

const ELLIPSIS: &str = "...";

/// `s` in single quotes, or in double quotes when it holds a single quote
/// and no double quote: `'hey'`, `"it's"`. Text over [`MAX_CHARS`] is
/// clipped and its full length given: `'aaa...' (200 characters)`.
pub fn quoted(s: &str) -> String {
    let q = if s.contains('\'') && !s.contains('"') { '"' } else { '\'' };
    wrapped(s, q)
}

/// `s` between two `q`, clipped and escaped as by [`quoted`].
pub fn wrapped(s: &str, q: char) -> String {
    match clip_body(s) {
        (body, false) => format!("{q}{body}{q}"),
        (body, true) => format!("{q}{body}{ELLIPSIS}{q} ({} characters)", s.chars().count()),
    }
}

/// `s` unquoted, escaped, and clipped with a trailing `...`: for text
/// whose kind is plain without quotes, such as a number.
pub fn clipped(s: &str) -> String {
    match clip_body(s) {
        (body, false) => body,
        (body, true) => format!("{body}{ELLIPSIS}"),
    }
}

fn clip_body(s: &str) -> (String, bool) {
    let all: Vec<String> = s.chars().map(escape).collect();
    let total: usize = all.iter().map(|e| e.chars().count()).sum();
    if total <= MAX_CHARS {
        return (all.concat(), false);
    }
    let room = MAX_CHARS - ELLIPSIS.len();
    let mut body = String::new();
    let mut used = 0;
    for e in &all {
        let n = e.chars().count();
        if used + n > room {
            break;
        }
        body.push_str(e);
        used += n;
    }
    (body, true)
}

fn escape(c: char) -> String {
    match c {
        '\n' => "\\n".into(),
        '\r' => "\\r".into(),
        '\t' => "\\t".into(),
        _ if c.is_control() || is_invisible_format(c) => format!("\\u{{{:x}}}", u32::from(c)),
        _ => c.to_string(),
    }
}

/// Zero-width and bidirectional formatting characters, which change how
/// the surrounding text is drawn without being seen themselves.
fn is_invisible_format(c: char) -> bool {
    matches!(u32::from(c), 0x200B..=0x200F | 0x202A..=0x202E | 0x2060..=0x2064 | 0x2066..=0x2069 | 0xFEFF)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn short_text_is_quoted_whole() {
        assert_eq!(quoted("hey"), "'hey'");
        assert_eq!(quoted(""), "''");
        assert_eq!(quoted("h\u{e9}llo"), "'h\u{e9}llo'");
    }

    #[test]
    fn the_quote_avoids_the_text() {
        assert_eq!(quoted("it's"), "\"it's\"");
        assert_eq!(quoted("'hi'"), "\"'hi'\"");
        assert_eq!(quoted("\"a\""), "'\"a\"'");
        assert_eq!(quoted("'a\""), "''a\"'");
    }

    #[test]
    fn long_text_is_clipped_with_its_length() {
        let long = "a".repeat(200);
        let shown = quoted(&long);
        assert_eq!(shown, format!("'{}...' (200 characters)", "a".repeat(MAX_CHARS - 3)));
        assert_eq!(quoted(&"a".repeat(MAX_CHARS)), format!("'{}'", "a".repeat(MAX_CHARS)));
        assert_eq!(clipped(&"1".repeat(100)), format!("{}...", "1".repeat(MAX_CHARS - 3)));
    }

    #[test]
    fn control_and_invisible_characters_are_escaped() {
        assert_eq!(quoted("ab\u{7}c"), "'ab\\u{7}c'");
        assert_eq!(quoted("ab\u{1b}[31m"), "'ab\\u{1b}[31m'");
        assert_eq!(quoted("a\tb\nc"), "'a\\tb\\nc'");
        assert_eq!(quoted("ab\u{202e}cd"), "'ab\\u{202e}cd'");
    }

    #[test]
    fn escapes_count_toward_the_limit_and_are_never_split() {
        let s = "\u{1b}".repeat(30);
        let shown = quoted(&s);
        assert!(shown.starts_with("'\\u{1b}"), "{shown}");
        assert!(shown.ends_with("\\u{1b}...' (30 characters)"), "{shown}");
        let body = shown.trim_start_matches('\'').split("...").next().unwrap();
        assert!(body.chars().count() <= MAX_CHARS - 3, "{shown}");
    }
}
