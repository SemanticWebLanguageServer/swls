//! RDF 1.2 Turtle: triple terms, reified triples, annotations, VERSION and
//! directional language tags.

use swls_e2e_tests::LspHarness;

const EX: &str = "http://ex.test/";
const RDF: &str = "http://www.w3.org/1999/02/22-rdf-syntax-ns#";

fn ex(local: &str) -> String {
    format!("<{EX}{local}>")
}

fn rdf(local: &str) -> String {
    format!("<{RDF}{local}>")
}

type Triple = (String, String, String);

/// The node `t` with `t rdf:subject s; rdf:predicate p; rdf:object o` among
/// `triples`, i.e. how a triple term is represented.
fn triple_term(triples: &[Triple], s: &str, p: &str, o: &str) -> String {
    let has = |t: &str, pred: &str, val: &str| {
        triples
            .iter()
            .any(|(a, b, c)| a == t && *b == rdf(pred) && c == val)
    };
    triples
        .iter()
        .map(|(a, _, _)| a)
        .find(|t| has(t, "subject", s) && has(t, "predicate", p) && has(t, "object", o))
        .unwrap_or_else(|| panic!("no triple term ({s} {p} {o}) in {triples:#?}"))
        .clone()
}

fn open(src: &str) -> (LspHarness, Vec<Triple>) {
    let mut h = LspHarness::new();
    let file = h.open_file_and_drain("file:///data.ttl", "turtle", src);
    assert!(!h.is_dirty(&file), "should parse without errors:\n{src}");
    let triples = h.triples(&file);
    (h, triples)
}

#[test_log::test]
fn triple_term_is_not_asserted() {
    let (_, triples) =
        open("@prefix ex: <http://ex.test/> .\nex:a ex:says <<( ex:b ex:c ex:d )>> .");
    let t = triple_term(&triples, &ex("b"), &ex("c"), &ex("d"));
    assert!(triples.contains(&(ex("a"), ex("says"), t)));
    assert!(!triples.contains(&(ex("b"), ex("c"), ex("d"))));
}

#[test_log::test]
fn reified_triple_as_subject_describes_its_reifier() {
    let (_, triples) =
        open("@prefix ex: <http://ex.test/> .\n<< ex:b ex:c ex:d ~ ex:r >> ex:source ex:e .");
    let t = triple_term(&triples, &ex("b"), &ex("c"), &ex("d"));
    assert!(triples.contains(&(ex("r"), rdf("reifies"), t)));
    assert!(triples.contains(&(ex("r"), ex("source"), ex("e"))));
    assert!(!triples.contains(&(ex("b"), ex("c"), ex("d"))));
}

#[test_log::test]
fn annotation_asserts_the_triple_and_describes_the_reifier() {
    let (_, triples) =
        open("@prefix ex: <http://ex.test/> .\nex:b ex:c ex:d ~ ex:r {| ex:certainty 0.9 |} .");
    assert!(triples.contains(&(ex("b"), ex("c"), ex("d"))));
    let t = triple_term(&triples, &ex("b"), &ex("c"), &ex("d"));
    assert!(triples.contains(&(ex("r"), rdf("reifies"), t)));
    assert!(triples
        .iter()
        .any(|(s, p, _)| *s == ex("r") && *p == ex("certainty")));
}

#[test_log::test]
fn annotation_block_without_reifier_uses_a_blank_node() {
    let (_, triples) =
        open("@prefix ex: <http://ex.test/> .\nex:b ex:c ex:d {| ex:source ex:e |} .");
    let t = triple_term(&triples, &ex("b"), &ex("c"), &ex("d"));
    let (reifier, _, _) = triples
        .iter()
        .find(|(_, p, o)| *p == rdf("reifies") && *o == t)
        .expect("a reifier");
    assert!(reifier.starts_with("_:"), "{reifier}");
    assert!(triples.contains(&(reifier.clone(), ex("source"), ex("e"))));
}

#[test_log::test]
fn version_and_directional_language_tags_parse() {
    let (mut h, triples) =
        open("VERSION \"1.2\"\n@prefix ex: <http://ex.test/> .\nex:a ex:label \"hello\"@en--ltr .");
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
        "@prefix ex: <http://ex.test/> .\n\
         ex:a ex:says <<( nope:b ex:c ex:d )>> .\n\
         ex:b ex:c ex:d {| also:source ex:e |} .",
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
