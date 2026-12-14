//! Error recovery in SPARQL (issue #50): a syntax error in a query with a
//! subquery is reported once, where it is, instead of on every token.

use swls_core::lsp_types::Diagnostic;
use swls_e2e_tests::LspHarness;

const URL: &str = "file:///query.rq";

/// The diagnostics for `text`, after the document first held `before`
/// (recovery used to depend on the previous version).
fn diagnostics(before: &str, text: &str) -> Vec<Diagnostic> {
    let mut h = LspHarness::new();
    let file = h.open_file_and_drain(URL, "sparql", before);
    h.run_diagnostics();
    h.update_file(&file, text);
    h.run_diagnostics().into_iter().map(|(_, d)| d).collect()
}

fn patterns(n: usize, indent: &str) -> Vec<String> {
    (0..n)
        .map(|i| format!("{indent}?s ex:p{i} ?o{i} ."))
        .collect()
}

/// A query whose WHERE clause is a subquery of `n` triple patterns, with
/// `typing` on its own line before the middle one. Returns the query and the
/// line `typing` is on.
fn subquery(n: usize, typing: &str) -> (String, u32) {
    let mut lines = vec![
        "PREFIX ex: <http://example.org/>".to_string(),
        "SELECT * WHERE {".into(),
        "  {".into(),
        "    SELECT ?s WHERE {".into(),
    ];
    let mut inner = patterns(n, "      ");
    inner.insert(n / 2, format!("      {typing}"));
    let line = (lines.len() + n / 2) as u32;
    lines.extend(inner);
    lines.extend(["    }".into(), "  }".into(), "}".into()]);
    (lines.join("\n"), line)
}

/// One diagnostic, on `line` or the line after it (an unfinished pattern is
/// noticed at the next token).
fn assert_one_near(diags: &[Diagnostic], line: u32) {
    assert_eq!(diags.len(), 1, "{diags:#?}");
    let at = diags[0].range.start.line;
    assert!(
        at == line || at == line + 1,
        "diagnostic on line {at}, error on line {line}: {diags:#?}"
    );
}

#[test_log::test]
fn unfinished_pattern_in_a_subquery() {
    let text = "SELECT * WHERE {\n  { SELECT ?s WHERE { ?s ?p } }\n}";
    assert_one_near(&diagnostics("SELECT * WHERE { ?s ?p ?o }", text), 1);
}

#[test_log::test]
fn unfinished_pattern_after_a_subquery() {
    let text = "SELECT * WHERE {\n  { SELECT ?s WHERE { ?s ?p ?o } }\n  ?s ?p\n}";
    assert_one_near(&diagnostics("SELECT * WHERE { ?s ?p ?o }", text), 2);
}

#[test_log::test]
fn unfinished_pattern_in_a_long_subquery() {
    for n in [5, 20, 40] {
        let (text, line) = subquery(n, "?s ex:new");
        assert_one_near(&diagnostics("SELECT * WHERE { ?s ?p ?o }", &text), line);
    }
}

/// A CONSTRUCT query of 20 patterns with an unfinished one on line 12,
/// and the versions of the document it follows in the tests below.
fn construct_after() -> (String, Vec<String>) {
    let mut lines = vec![
        "PREFIX ex: <http://example.org/>".to_string(),
        "CONSTRUCT { ?s ?p ?o } WHERE {".into(),
    ];
    lines.extend(patterns(20, "  "));
    lines.push("}".into());
    let valid = lines.join("\n");
    lines.insert(12, "  ?s ex:new".into());
    let invalid = lines.join("\n");
    let before = vec![
        "SELECT * WHERE { ?s ?p ?o }".to_string(),
        valid,
        "PREFIX ex: <http://example.org/>\nSELECT * WHERE {\n  ?s ex:p0 ?o0 .\n  ?s ex:new\n}"
            .into(),
    ];
    (invalid, before)
}

#[test_log::test]
fn error_is_found_whatever_the_previous_version() {
    let (invalid, before) = construct_after();
    for before in &before {
        let diags = diagnostics(before, &invalid);
        assert!(
            diags
                .iter()
                .any(|d| d.range.start.line == 12 || d.range.start.line == 13),
            "after {before:?}: {diags:#?}"
        );
    }
}

/// A fresh parse of this query reports only the unfinished pattern, but an
/// incremental re-parse from a different previous version also flags valid
/// parts (the CONSTRUCT template, the closing brace). That happens inside
/// `rdf_parsers::parse_incremental`.
#[test_log::test]
#[ignore = "rdf-parsers 0.6.0: incremental re-parse adds diagnostics a fresh parse doesn't"]
fn recovery_does_not_depend_on_the_previous_version() {
    let (invalid, before) = construct_after();
    for before in &before {
        assert_one_near(&diagnostics(before, &invalid), 12);
    }
}

#[test_log::test]
fn valid_subquery_has_no_diagnostics() {
    let text = "SELECT * WHERE {\n  { SELECT ?s WHERE { ?s ?p ?o } }\n}";
    assert!(diagnostics("SELECT * WHERE { ?s ?p ?o }", text).is_empty());
}
