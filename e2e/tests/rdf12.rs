//! RDF 1.2 Turtle: triple terms, reified triples, annotations, VERSION and
//! directional language tags.

use swls_e2e_tests::LspHarness;

const EX: &str = "http://ex.test/";
const RDF: &str = "http://www.w3.org/1999/02/22-rdf-syntax-ns#";
const PREFIX: &str = "@prefix ex: <http://ex.test/> .\n";

fn ex(local: &str) -> String {
    format!("<{EX}{local}>")
}

fn rdf(local: &str) -> String {
    format!("<{RDF}{local}>")
}

/// The triple term `<<( ex:s ex:p ex:o )>>` as the server writes it.
fn tt(s: &str, p: &str, o: &str) -> String {
    format!("<<( {} {} {} )>>", ex(s), ex(p), ex(o))
}

type Triple = (String, String, String);

fn open(body: &str) -> (LspHarness, Vec<Triple>) {
    let src = format!("{PREFIX}{body}");
    let mut h = LspHarness::new();
    let file = h.open_file_and_drain("file:///data.ttl", "turtle", &src);
    assert!(!h.is_dirty(&file), "should parse without errors:\n{src}");
    let triples = h.triples(&file);
    (h, triples)
}

fn assert_has(triples: &[Triple], s: &str, p: &str, o: &str) {
    let t = (s.to_string(), p.to_string(), o.to_string());
    assert!(triples.contains(&t), "no {t:?} in {triples:#?}");
}

#[test_log::test]
fn triple_term_is_an_object_and_is_not_asserted() {
    let (_, triples) = open("ex:a ex:says <<( ex:b ex:c ex:d )>> .");
    assert_eq!(triples.len(), 1, "{triples:#?}");
    assert_has(&triples, &ex("a"), &ex("says"), &tt("b", "c", "d"));
}

#[test_log::test]
fn equal_triple_terms_are_the_same_term() {
    let (_, triples) =
        open("ex:a ex:says <<( ex:b ex:c ex:d )>> .\nex:e ex:says <<( ex:b ex:c ex:d )>> .");
    assert_eq!(triples[0].2, triples[1].2);
}

#[test_log::test]
fn literals_in_triple_terms_keep_their_datatype_and_language() {
    let (_, triples) = open(
        "ex:a ex:says <<( ex:b ex:c \"x\"@en )>> .\n\
         ex:a ex:says <<( ex:b ex:c 1 )>> .\n\
         ex:a ex:says <<( ex:b ex:c \"1\" )>> .",
    );
    let objects: Vec<_> = triples.iter().map(|t| t.2.as_str()).collect();
    assert_eq!(
        objects,
        [
            format!("<<( {} {} \"x\"@en )>>", ex("b"), ex("c")),
            format!(
                "<<( {} {} \"1\"^^<http://www.w3.org/2001/XMLSchema#integer> )>>",
                ex("b"),
                ex("c")
            ),
            format!("<<( {} {} \"1\" )>>", ex("b"), ex("c")),
        ]
    );
}

#[test_log::test]
fn reified_triple_as_subject_describes_its_reifier() {
    let (_, triples) = open("<< ex:b ex:c ex:d ~ ex:r >> ex:source ex:e .");
    assert_has(&triples, &ex("r"), &rdf("reifies"), &tt("b", "c", "d"));
    assert_has(&triples, &ex("r"), &ex("source"), &ex("e"));
    assert_eq!(triples.len(), 2, "{triples:#?}");
}

#[test_log::test]
fn annotation_asserts_the_triple_and_describes_the_reifier() {
    let (_, triples) = open("ex:b ex:c ex:d ~ ex:r {| ex:source ex:e |} .");
    assert_has(&triples, &ex("b"), &ex("c"), &ex("d"));
    assert_has(&triples, &ex("r"), &rdf("reifies"), &tt("b", "c", "d"));
    assert_has(&triples, &ex("r"), &ex("source"), &ex("e"));
    assert_eq!(triples.len(), 3, "{triples:#?}");
}

#[test_log::test]
fn annotation_block_without_reifier_uses_a_blank_node() {
    let (_, triples) = open("ex:b ex:c ex:d {| ex:source ex:e |} .");
    let (reifier, _, _) = triples
        .iter()
        .find(|(_, p, o)| *p == rdf("reifies") && *o == tt("b", "c", "d"))
        .expect("a reifier");
    assert!(reifier.starts_with("_:"), "{reifier}");
    assert_has(&triples, reifier, &ex("source"), &ex("e"));
}

#[test_log::test]
fn version_and_directional_language_tags_parse() {
    let (mut h, triples) = open("VERSION \"1.2\"\nex:a ex:label \"hello\"@en--ltr .");
    assert_eq!(triples.len(), 1, "{triples:#?}");
    let diags = h.run_diagnostics();
    assert!(diags.is_empty(), "{diags:#?}");
}

#[test_log::test]
fn undefined_prefix_inside_rdf12_terms_is_flagged() {
    let mut h = LspHarness::new();
    h.open_file_and_drain(
        "file:///data.ttl",
        "turtle",
        &format!(
            "{PREFIX}ex:a ex:says <<( nope:b ex:c ex:d )>> .\n\
             ex:b ex:c ex:d {{| also:source ex:e |}} ."
        ),
    );
    let messages: Vec<_> = h
        .run_diagnostics()
        .into_iter()
        .map(|(_, d)| d.message)
        .collect();
    for prefix in ["nope", "also"] {
        assert!(
            messages
                .iter()
                .any(|m| m.contains(&format!("\"{prefix}\""))),
            "no undefined-prefix diagnostic for {prefix}: {messages:#?}"
        );
    }
}

#[test_log::test]
fn rename_reaches_terms_inside_triple_terms() {
    let mut h = LspHarness::new();
    let src = format!("{PREFIX}ex:b ex:c ex:d .\nex:a ex:says <<( ex:b ex:c ex:d )>> .");
    let file = h.open_file_and_drain("file:///data.ttl", "turtle", &src);
    // From inside the triple term: `ex:b` on line 2, column 17.
    let mut lines: Vec<_> = h
        .rename(&file, 2, 18, "ex:z")
        .into_iter()
        .map(|(_, e)| (e.range.start.line, e.range.start.character))
        .collect();
    lines.sort();
    assert_eq!(lines, [(1, 0), (2, 17)]);
}

const SHAPES_URL: &str = "https://shapes.test/claims.ttl";
const SHAPES: &str = "@prefix ex: <http://ex.test/> .
@prefix sh: <http://www.w3.org/ns/shacl#> .
ex:ClaimShape a sh:NodeShape ;
  sh:targetClass ex:Claim ;
  sh:property [ sh:path ex:states ; sh:minCount 1 ] .
";

#[test_log::test]
fn shapes_validate_documents_with_triple_terms() {
    let mut h = LspHarness::with_resources([(SHAPES_URL, SHAPES)]);
    h.load_config(|c| {
        c.shapes.insert(SHAPES_URL.into());
    });
    h.open_file_and_drain(
        "file:///claims.ttl",
        "turtle",
        &format!(
            "{PREFIX}ex:c1 a ex:Claim ; ex:states <<( ex:b ex:c ex:d )>> .\n\
             ex:c2 a ex:Claim ."
        ),
    );
    let diags = h.run_diagnostics();
    let min_count: Vec<_> = diags
        .iter()
        .filter(|(_, d)| d.message.to_lowercase().contains("mincount"))
        .map(|(_, d)| d.range.start.line)
        .collect();
    // ex:c1 states a triple term, so only ex:c2 misses ex:states.
    assert_eq!(min_count, [2], "{diags:#?}");
}
