//! Prefixes used outside triple patterns in SPARQL (issue #51): in FILTER,
//! BIND, VALUES, ORDER BY and SELECT expressions.

use swls_e2e_tests::LspHarness;

const XSD: &str = "PREFIX xsd: <http://www.w3.org/2001/XMLSchema#>\n";

fn prefix_messages(body: &str) -> Vec<String> {
    let mut h = LspHarness::new();
    h.open_file_and_drain("file:///query.rq", "sparql", &format!("{XSD}{body}"));
    h.run_diagnostics()
        .into_iter()
        .map(|(_, d)| d.message)
        .filter(|m| m.contains("prefix") || m.contains("Prefix"))
        .collect()
}

#[test_log::test]
fn prefix_used_outside_triple_patterns_is_not_unused() {
    for body in [
        "SELECT * WHERE {\n  ?s ?p ?o .\n  FILTER(datatype(?o) = xsd:string)\n}",
        "SELECT * WHERE { ?s ?p ?o . FILTER(xsd:integer(?o) > 3) }",
        "SELECT * WHERE { ?s ?p ?o . BIND(xsd:string AS ?t) }",
        "SELECT (xsd:string AS ?t) WHERE { ?s ?p ?o . }",
        "SELECT * WHERE { ?s ?p ?o . } ORDER BY xsd:string(?o)",
        "SELECT * WHERE { ?s ?p ?o . VALUES ?t { xsd:string } }",
    ] {
        let messages = prefix_messages(body);
        assert!(messages.is_empty(), "{body}\n{messages:#?}");
    }
}

#[test_log::test]
fn declared_but_unused_prefix_is_still_reported() {
    let messages = prefix_messages("SELECT * WHERE { ?s ?p ?o . }");
    assert_eq!(messages.len(), 1, "{messages:#?}");
    assert!(messages[0].contains("\"xsd\""), "{messages:#?}");
}

#[test_log::test]
fn undefined_prefix_in_a_filter_is_flagged_once() {
    let messages = prefix_messages("SELECT * WHERE { ?s ?p xsd:string . FILTER(?o = ex:thing) }");
    assert_eq!(messages, ["Undefined prefix \"ex\""], "{messages:#?}");
}

#[test_log::test]
fn undefined_prefix_in_a_triple_pattern_is_flagged_once() {
    let messages = prefix_messages("SELECT * WHERE { ?s ex:p xsd:string . }");
    assert_eq!(messages, ["Undefined prefix \"ex\""], "{messages:#?}");
}
