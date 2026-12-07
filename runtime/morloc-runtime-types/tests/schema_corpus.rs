//! Every schema the compiler's printer emits parses, its hinted and
//! hint-free forms mean one type, and a compiled entry of the pair writes
//! the hint-free form. The corpus is written by the compiler's test suite
//! (test-suite/SchemaHintTests.hs).

use morloc_runtime_types::schema::{parse_schema, schemas_equivalent, SchemaRoot};

#[test]
fn every_printed_schema_parses_and_means_its_hint_free_form() {
    let corpus = include_str!("schema-corpus.txt");
    let mut n = 0;
    for line in corpus.lines() {
        let (concrete, general) = line.split_once('\t').expect("concrete<TAB>general");
        let parse = |form: &str, text: &str| {
            parse_schema(text).unwrap_or_else(|e| panic!("{form} schema {text:?} does not parse: {e}"))
        };
        let (c, g) = (parse("concrete", concrete), parse("general", general));
        assert!(schemas_equivalent(&c, &g) && schemas_equivalent(&g, &c), "{concrete:?} and {general:?}");
        let root = SchemaRoot::compiled(concrete, Some(general))
            .unwrap_or_else(|e| panic!("{concrete:?} with {general:?}: {e}"));
        assert_eq!(root.text(), general);
        n += 1;
    }
    assert!(n > 100, "corpus has only {n} lines");
}
