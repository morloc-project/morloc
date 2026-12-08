//! FMT-12: the canonical schema text of a `view --pattern` result that is a
//! part of its input's type. The one schema writer in the runtime; every
//! other path copies text the compiler wrote. Held to the compiler's corpus
//! (runtime/morloc-runtime-types/tests/schema-canonical.tsv) by the test
//! below.

use std::collections::HashMap;

use morloc_runtime_types::schema::{handle_storage, Schema, SerialType, MAX_SCHEMA_DEPTH};

const MAX_CANONICAL_BYTES: usize = 1 << 20;

fn digit(n: usize) -> char {
    match n {
        0..=9 => (b'0' + n as u8) as char,
        10..=35 => (b'a' + (n - 10) as u8) as char,
        36..=61 => (b'A' + (n - 36) as u8) as char,
        62 => '+',
        _ => '/',
    }
}

fn write_count(buf: &mut String, n: usize) {
    let mut rest = n;
    while rest >= 64 {
        buf.push('=');
        buf.push(digit(rest % 64));
        rest /= 64;
    }
    buf.push(digit(rest));
}

fn write_key(buf: &mut String, key: &str) {
    write_count(buf, key.len());
    buf.push_str(key);
}

/// A node of a schema graph: its text interleaved with its children (one
/// piece more than it has children) and the nesting depth its own text adds.
struct Node {
    pieces: Vec<String>,
    kids: Vec<usize>,
    depth: usize,
}

fn leaf(s: &Schema, buf: &mut String) {
    match s.serial_type {
        SerialType::Nil => buf.push('z'),
        SerialType::Bool => buf.push('b'),
        SerialType::Sint8 => buf.push_str("i1"),
        SerialType::Sint16 => buf.push_str("i2"),
        SerialType::Sint32 => buf.push_str("i4"),
        SerialType::Sint64 => buf.push_str("i8"),
        SerialType::Uint8 => buf.push_str("u1"),
        SerialType::Uint16 => buf.push_str("u2"),
        SerialType::Uint32 => buf.push_str("u4"),
        SerialType::Uint64 => buf.push_str("u8"),
        SerialType::Float32 => buf.push_str("f4"),
        SerialType::Float64 => buf.push_str("f8"),
        SerialType::String => buf.push('s'),
        SerialType::Int => buf.push('j'),
        SerialType::Enum => {
            buf.push('e');
            write_count(buf, s.size);
            for key in &s.keys {
                write_key(buf, key);
            }
        }
        SerialType::Alphabet => {
            buf.push('A');
            write_count(buf, s.alphabet_symbols().count());
            buf.push_str(&s.alphabet_spelling());
        }
        SerialType::Array
        | SerialType::Optional
        | SerialType::Tuple
        | SerialType::Map
        | SerialType::Table
        | SerialType::Variant
        | SerialType::IFile
        | SerialType::OStream
        | SerialType::IStream
        | SerialType::Recur => unreachable!("not a leaf: {:?}", s.serial_type),
    }
}

/// One node per node of the tree; a back-reference is an edge to the
/// declaration enclosing it.
fn graph(root: &Schema) -> Result<Vec<Node>, String> {
    fn add(s: &Schema, scope: &mut Vec<(String, usize)>, nodes: &mut Vec<Node>) -> Result<usize, String> {
        if s.serial_type == SerialType::Recur {
            let name = s.name.as_deref().unwrap_or("");
            return match scope.iter().rev().find(|(n, _)| n == name) {
                Some((_, i)) => Ok(*i),
                None => Err(format!("a schema refers back to '{name}' outside any declaration of it")),
            };
        }
        let id = nodes.len();
        nodes.push(Node { pieces: Vec::new(), kids: Vec::new(), depth: 0 });
        if let Some(n) = &s.name {
            scope.push((n.clone(), id));
        }
        let mut pieces = Vec::new();
        let mut kids = Vec::new();
        let mut cur = String::new();
        let mut depth = 0;
        let mut kid = |c: &Schema, cur: &mut String, scope: &mut Vec<(String, usize)>, nodes: &mut Vec<Node>| {
            pieces.push(std::mem::take(cur));
            kids.push(add(c, scope, nodes)?);
            Ok::<(), String>(())
        };
        match s.serial_type {
            SerialType::Array => {
                cur.push('a');
                if let Some(n) = s.array_dim() {
                    cur.push(':');
                    cur.push_str(&n.to_string());
                }
                kid(&s.parameters[0], &mut cur, scope, nodes)?;
            }
            SerialType::Optional => {
                cur.push('?');
                kid(&s.parameters[0], &mut cur, scope, nodes)?;
            }
            SerialType::Tuple => {
                cur.push('t');
                write_count(&mut cur, s.size);
                for p in &s.parameters {
                    kid(p, &mut cur, scope, nodes)?;
                }
            }
            SerialType::Map | SerialType::Table => {
                if s.serial_type == SerialType::Map {
                    cur.push('m');
                    write_count(&mut cur, s.size);
                } else {
                    cur.push('T');
                    if s.size > 0 {
                        cur.push(':');
                        write_count(&mut cur, s.size);
                    }
                }
                for (i, p) in s.parameters.iter().enumerate() {
                    if let Some(key) = s.keys.get(i) {
                        write_key(&mut cur, key);
                    }
                    kid(p, &mut cur, scope, nodes)?;
                }
            }
            SerialType::Variant => {
                cur.push('v');
                write_count(&mut cur, s.size);
                for (i, arm) in s.parameters.iter().enumerate() {
                    if let Some(key) = s.keys.get(i) {
                        write_key(&mut cur, key);
                    }
                    write_count(&mut cur, arm.size);
                    for field in &arm.parameters {
                        kid(field, &mut cur, scope, nodes)?;
                    }
                }
            }
            SerialType::IFile | SerialType::OStream | SerialType::IStream => {
                let stored = handle_storage(s).ok_or("a stream handle schema names no storage")?;
                let (text, d) = text_and_depth(stored.tree())?;
                cur.push(if s.serial_type == SerialType::IFile {
                    'F'
                } else if s.serial_type == SerialType::OStream {
                    'O'
                } else {
                    'I'
                });
                write_key(&mut cur, &text);
                depth = d + 1;
            }
            SerialType::Nil
            | SerialType::Bool
            | SerialType::Sint8
            | SerialType::Sint16
            | SerialType::Sint32
            | SerialType::Sint64
            | SerialType::Uint8
            | SerialType::Uint16
            | SerialType::Uint32
            | SerialType::Uint64
            | SerialType::Float32
            | SerialType::Float64
            | SerialType::String
            | SerialType::Int
            | SerialType::Enum
            | SerialType::Alphabet
            | SerialType::Recur => leaf(s, &mut cur),
        }
        pieces.push(cur);
        if s.name.is_some() {
            scope.pop();
        }
        nodes[id] = Node { pieces, kids, depth };
        Ok(id)
    }
    let mut nodes = Vec::new();
    add(root, &mut Vec::new(), &mut nodes)?;
    Ok(nodes)
}

/// The class of each node in the coarsest partition where two nodes share a
/// class only if their pieces are equal and their children, in order, share
/// classes.
fn minimal_classes(nodes: &[Node]) -> Vec<usize> {
    fn number<K: std::hash::Hash + Eq>(keys: Vec<K>) -> (Vec<usize>, usize) {
        let mut table = HashMap::new();
        let classes = keys
            .into_iter()
            .map(|k| {
                let n = table.len();
                *table.entry(k).or_insert(n)
            })
            .collect();
        (classes, table.len())
    }
    let (mut classes, mut count) = number(nodes.iter().map(|n| (&n.pieces, n.depth)).collect());
    loop {
        let keys = nodes
            .iter()
            .enumerate()
            .map(|(i, n)| (classes[i], n.kids.iter().map(|k| classes[*k]).collect::<Vec<_>>()))
            .collect();
        let (next, next_count) = number(keys);
        if next_count == count {
            return classes;
        }
        classes = next;
        count = next_count;
    }
}

enum Tok {
    Text(String),
    Binder(usize),
    Ref(usize),
}

/// The canonical text of a schema, without hints (FMT-12): the minimal
/// graph printed depth first from the root, a node open on the path written
/// as a back-reference and declared exactly where one names it, binders
/// numbered in the order they are first declared.
pub(super) fn canonical_text(schema: &Schema) -> Result<String, String> {
    text_and_depth(schema).map(|(text, _)| text)
}

fn text_and_depth(schema: &Schema) -> Result<(String, usize), String> {
    let nodes = graph(schema)?;
    let classes = minimal_classes(&nodes);
    let mut rep = vec![usize::MAX; nodes.len()];
    for (i, c) in classes.iter().enumerate() {
        if rep[*c] == usize::MAX {
            rep[*c] = i;
        }
    }
    struct Walk<'a> {
        nodes: &'a [Node],
        classes: &'a [usize],
        rep: &'a [usize],
        open: Vec<bool>,
        toks: Vec<Tok>,
        bytes: usize,
    }
    impl Walk<'_> {
        // The classes referred back to below, outside their own
        // declarations, and the deepest level below this node's own.
        fn visit(&mut self, c: usize, path: usize) -> Option<(Vec<usize>, usize)> {
            if path > MAX_SCHEMA_DEPTH || self.bytes > MAX_CANONICAL_BYTES {
                return None;
            }
            if self.open[c] {
                self.toks.push(Tok::Ref(c));
                self.bytes += 4;
                return Some((vec![c], 0));
            }
            self.open[c] = true;
            let slot = self.toks.len();
            self.toks.push(Tok::Text(String::new()));
            let node = &self.nodes[self.rep[c]];
            let mut refs = Vec::new();
            let mut deepest = node.depth;
            for (i, piece) in node.pieces.iter().enumerate() {
                self.bytes += piece.len();
                self.toks.push(Tok::Text(piece.clone()));
                if let Some(k) = node.kids.get(i) {
                    let (r, d) = self.visit(self.classes[*k], path + 1)?;
                    refs.extend(r);
                    deepest = deepest.max(d + 1);
                }
            }
            self.open[c] = false;
            if refs.contains(&c) {
                self.toks[slot] = Tok::Binder(c);
                refs.retain(|r| *r != c);
                deepest += 1;
            }
            refs.sort_unstable();
            refs.dedup();
            Some((refs, deepest))
        }
    }
    let mut walk = Walk {
        nodes: &nodes,
        classes: &classes,
        rep: &rep,
        open: vec![false; nodes.len()],
        toks: Vec::new(),
        bytes: 0,
    };
    let too_deep = || format!("schema nesting exceeds {MAX_SCHEMA_DEPTH} levels");
    let (_, depth) = walk.visit(classes[0], 0).ok_or_else(|| {
        if walk.bytes > MAX_CANONICAL_BYTES {
            format!("a schema's canonical text exceeds {MAX_CANONICAL_BYTES} bytes")
        } else {
            too_deep()
        }
    })?;
    if depth > MAX_SCHEMA_DEPTH {
        return Err(too_deep());
    }
    let mut names: HashMap<usize, String> = HashMap::new();
    let mut out = String::new();
    for tok in walk.toks {
        match tok {
            Tok::Text(t) => out.push_str(&t),
            Tok::Binder(c) => {
                let next = names.len() + 1;
                let name = names.entry(c).or_insert_with(|| next.to_string());
                out.push('&');
                write_key(&mut out, name);
            }
            Tok::Ref(c) => {
                out.push('^');
                write_key(&mut out, &names[&c]);
            }
        }
    }
    Ok((out, depth))
}

#[cfg(test)]
mod tests {
    use super::canonical_text;
    use morloc_runtime_types::schema::parse_schema;

    // FMT-12
    #[test]
    fn every_corpus_text_is_written_as_its_hint_free_canonical_text() {
        let mut rows = 0;
        for line in include_str!("../../../morloc-runtime-types/tests/schema-canonical.tsv").lines() {
            if line.is_empty() || line.starts_with('#') {
                continue;
            }
            let cols: Vec<&str> = line.split('\t').collect();
            assert_eq!(cols.len(), 3, "malformed corpus row {line:?}");
            if cols[1] == "refuse" {
                continue;
            }
            let canonical = if cols[1] == "=" { cols[0] } else { cols[1] };
            let general = if cols[2] == "=" { canonical } else { cols[2] };
            for text in [cols[0], canonical, general] {
                let tree = parse_schema(text).unwrap_or_else(|e| panic!("{text:?} does not parse: {e}"));
                let got = canonical_text(&tree).unwrap_or_else(|e| panic!("{text:?} is not written: {e}"));
                assert_eq!(got, general, "canonical text of {text:?}");
            }
            rows += 1;
        }
        assert!(rows > 40, "corpus has only {rows} rows");
    }

    // A field of a rose tree refers back to the tree; the pattern walk
    // hands it on rerooted, and its text is closed and canonical.
    #[test]
    fn a_part_of_a_recursive_type_is_written_closed() {
        use morloc_runtime_types::pattern::{check_pattern_against_schema, parse_pattern};
        use morloc_runtime_types::schema::schemas_equivalent;
        let root = parse_schema("a&1At2i4a^1A").unwrap();
        for pattern in [".[0]", ".[0].1", ".[0].1.[0].0"] {
            let part = check_pattern_against_schema(&parse_pattern(pattern).unwrap(), &root).unwrap();
            let text = canonical_text(&part).unwrap();
            let back = parse_schema(&text).unwrap_or_else(|e| panic!("{pattern}: {text:?}: {e}"));
            assert!(schemas_equivalent(&back, &part), "{pattern}: {text:?}");
            assert_eq!(canonical_text(&back).unwrap(), text, "{pattern}");
        }
    }

    // FMT-14
    #[test]
    fn an_alphabet_is_written_as_its_sorted_symbols() {
        for text in ["A4ACGT", "A2%2DA", "A1%00", "A1%FF", "aA4ACGT", "?a:3A2%0Aa", "m11xA3%229%5C"] {
            let tree = parse_schema(text).unwrap();
            assert_eq!(canonical_text(&tree).unwrap(), text);
        }
        assert_eq!(canonical_text(&parse_schema("<dna>aA4ACGT").unwrap()).unwrap(), "aA4ACGT");
        let every: String = (0u8..=255).map(|b| if b.is_ascii_alphanumeric() { char::from(b).to_string() } else { format!("%{b:02X}") }).collect();
        let text = format!("A=04{every}");
        assert_eq!(canonical_text(&parse_schema(&text).unwrap()).unwrap(), text);
    }

    // The one writer has one caller: view's packet output of a pattern.
    #[test]
    fn the_canonical_writer_has_one_caller() {
        assert_eq!(include_str!("../view.rs").matches("canonical::canonical_text(").count(), 1);
    }
}
