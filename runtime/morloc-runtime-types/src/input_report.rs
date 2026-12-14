//! A located report of a rejected input value (CLI-23), and its encoding
//! in a C error string.
//!
//! A report crosses the C `errmsg` boundary as text that starts with
//! [`MARK`] and holds its fields separated by [`SEP`]. A receiver that
//! knows the argument (the nexus, the daemon) decodes it and writes its
//! own headline; any other receiver shows it through [`humanize`].

/// The first character of an encoded report.
pub const MARK: char = '\u{1e}';
/// The separator between an encoded report's fields.
pub const SEP: char = '\u{1f}';

/// Where a rejected value is and what is wrong with it.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct InputReport {
    /// The input the text came from, e.g. `file 'x.json'`, `stdin`,
    /// `--age`; empty when the caller names it.
    pub source: String,
    /// The path to the offending value from the root, in jq syntax
    /// (`.ages[1]`); empty for the root or when the text was generated.
    pub path: String,
    /// `line L, column C`; empty for one-line text.
    pub location: String,
    /// What was expected and what was found.
    pub message: String,
    /// The offending line with a caret line under it; empty when the text
    /// is not the user's.
    pub excerpt: String,
}

impl InputReport {
    /// The report as one line: `in <source> at <path>, <location>: <message>`.
    pub fn summary(&self) -> String {
        let mut place: Vec<String> = Vec::new();
        if !self.source.is_empty() {
            place.push(format!("in {}", self.source));
        }
        if !self.path.is_empty() {
            place.push(format!("at {}", self.path));
        }
        let mut head = place.join(" ");
        if !self.location.is_empty() {
            if !head.is_empty() {
                head.push_str(", ");
            }
            head.push_str(&self.location);
        }
        if head.is_empty() {
            self.message.clone()
        } else {
            format!("{}: {}", head, self.message)
        }
    }

    /// The summary, then the excerpt indented by `indent` spaces.
    pub fn block(&self, indent: usize) -> String {
        let pad = " ".repeat(indent);
        let mut out = format!("{}{}", pad, self.summary());
        for line in self.excerpt.lines() {
            out.push('\n');
            out.push_str(&pad);
            out.push_str("  ");
            out.push_str(line);
        }
        out
    }

    /// The report in its error-string encoding.
    pub fn encode(&self) -> String {
        let clean = |s: &str| s.replace([MARK, SEP], "?");
        format!(
            "{MARK}{}{SEP}{}{SEP}{}{SEP}{}{SEP}{}",
            clean(&self.source),
            clean(&self.path),
            clean(&self.location),
            clean(&self.message),
            clean(&self.excerpt),
        )
    }

    /// The report an error string encodes, or None when it holds none.
    pub fn decode(text: &str) -> Option<InputReport> {
        let body = text.strip_prefix(MARK)?;
        let f: Vec<&str> = body.split(SEP).collect();
        match f[..] {
            [source, path, location, message, excerpt] => Some(InputReport {
                source: source.into(),
                path: path.into(),
                location: location.into(),
                message: message.into(),
                excerpt: excerpt.into(),
            }),
            _ => None,
        }
    }

    /// The report with `ctx` as its outermost source: `ctx` alone when it
    /// has none, else `<source> of <ctx>`.
    pub fn within(mut self, ctx: &str) -> InputReport {
        self.source = if self.source.is_empty() { ctx.to_string() } else { format!("{} of {}", self.source, ctx) };
        self
    }
}

/// An error string with `ctx` prefixed: an encoded report gets `ctx` as
/// its source and stays encoded; any other text reads `ctx: text`.
pub fn with_context(text: &str, ctx: &str) -> String {
    match InputReport::decode(text) {
        Some(r) => r.within(ctx).encode(),
        None => format!("{}: {}", ctx, text),
    }
}

/// An error string as a person reads it: an encoded report becomes its
/// summary line; other text is unchanged.
pub fn humanize(text: &str) -> String {
    match InputReport::decode(text) {
        Some(r) => r.summary(),
        None => text.to_string(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn sample() -> InputReport {
        InputReport {
            source: String::new(),
            path: ".ages[1]".into(),
            location: "line 3, column 15".into(),
            message: "expected an integer, got the string \"x\"".into(),
            excerpt: "  \"ages\": [1, \"x\"],\n              ^^^".into(),
        }
    }

    #[test]
    fn encode_decode_round_trip() {
        let r = sample();
        assert_eq!(InputReport::decode(&r.encode()), Some(r));
    }

    #[test]
    fn plain_text_is_not_a_report() {
        assert_eq!(InputReport::decode("expected value"), None);
        assert_eq!(humanize("expected value"), "expected value");
    }

    #[test]
    fn context_nests_outward() {
        let enc = with_context(&with_context(&sample().encode(), "line 2"), "file 'a.txt'");
        let r = InputReport::decode(&enc).unwrap();
        assert_eq!(r.source, "line 2 of file 'a.txt'");
        assert_eq!(with_context("boom", "stdin"), "stdin: boom");
    }

    #[test]
    fn summary_names_every_part() {
        let r = sample().within("file 'rec.json'");
        assert_eq!(
            r.summary(),
            "in file 'rec.json' at .ages[1], line 3, column 15: expected an integer, got the string \"x\""
        );
        let bare = InputReport { message: "expected an integer, got the bare word 'ggg'".into(), ..Default::default() };
        assert_eq!(bare.summary(), "expected an integer, got the bare word 'ggg'");
    }

    #[test]
    fn separators_in_fields_cannot_break_the_encoding() {
        let r = InputReport { message: format!("a{SEP}b{MARK}c"), ..Default::default() };
        assert_eq!(InputReport::decode(&r.encode()).unwrap().message, "a?b?c");
    }
}
