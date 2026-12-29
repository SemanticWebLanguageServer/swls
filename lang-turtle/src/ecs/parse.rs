use std::collections::HashMap;

use bevy_ecs::prelude::*;
use rdf_parsers::{turtle::SyntaxKind, PrevParseInfo};
use rowan::NodeOrToken;
use swls_core::prelude::*;
use swls_lang_rdf_base::traits::TurtleExt;
use tracing::instrument;

use crate::{
    lang::parser::{parse_new, TurtleNode},
    TurtleLang,
};

/// Extract CST leaf tokens (skipping whitespace) and comments from the syntax tree.
fn extract_cst_tokens(
    syntax: &TurtleNode,
    source: &str,
) -> (Vec<Spanned<rowan::SyntaxKind>>, Vec<Spanned<String>>) {
    let mut tokens = Vec::new();
    let mut comments = Vec::new();

    for node_or_token in syntax.descendants_with_tokens() {
        if let NodeOrToken::Token(t) = node_or_token {
            let kind = t.kind();
            if kind == SyntaxKind::WhiteSpace {
                continue;
            }
            let range = t.text_range();
            let span = usize::from(range.start())..usize::from(range.end());
            let rowan_kind = rowan::SyntaxKind(kind as u16);

            if kind == SyntaxKind::Comment {
                let text = t.text().to_string();
                comments.push(spanned(text, span.clone()));
            }

            tokens.push(spanned(rowan_kind, span));
        }
    }

    // Validate spans against source length
    let src_len = source.len();
    tokens.retain(|t| t.span().start <= src_len && t.span().end <= src_len);
    comments.retain(|c| c.span().start <= src_len && c.span().end <= src_len);

    (tokens, comments)
}

#[instrument(skip(query, commands, prev_infos, config), name = "parse_turtle")]
pub fn parse_turtle_system(
    query: Query<(Entity, &Source, &Label, Option<&Open>), (Changed<Source>, With<TurtleLang>)>,
    mut commands: Commands,
    mut prev_infos: Local<HashMap<String, PrevParseInfo>>,
    config: Res<ServerConfig>,
) {
    if !config.config.turtle.unwrap_or(true) {
        return;
    }
    for (entity, source, label, open) in &query {
        let span = tracing::info_span!("parse_turtle", label = label.to_string());
        let _enter = span.enter();

        // For open (user-edited) documents, don't reuse incremental state.
        let prev = if open.is_none() {
            prev_infos.get(label.as_str())
        } else {
            None
        };
        let (turtle, errors, new_prev, syntax, node) =
            parse_new(source.0.as_str(), label.as_str(), prev);

        tracing::debug!(
            "{} triples ({} parse errors)",
            turtle.triples.len(),
            errors.len()
        );
        if open.is_some() {
            for e in &errors {
                tracing::debug!("Parse error {:?}: {}", e.range, e.msg);
            }
        }

        prev_infos.insert(label.to_string(), new_prev);

        let (cst_tokens, cst_comments) = extract_cst_tokens(&syntax, source.0.as_str());

        let span = 0..source.0.len();
        let element = Element(swls_core::prelude::spanned(turtle, span));
        if errors.is_empty() {
            commands
                .entity(entity)
                .insert((
                    element,
                    Errors(errors),
                    CstTokens(cst_tokens),
                    Comments(cst_comments),
                ))
                .insert(Wrapped(node))
                .remove::<Dirty>();
        } else {
            commands.entity(entity).insert((
                element,
                Errors(errors),
                CstTokens(cst_tokens),
                Comments(cst_comments),
                Dirty,
            ));
        }
    }
}

/// Generic ECS system that extracts RDF triples from any language whose element
/// implements [`TurtleExt`] (i.e. uses `rdf_parsers::model::Turtle` as its parsed model).
///
/// Register this in your language crate's `setup_parsing()` after the parse system,
/// using `.before(swls_core::feature::parse::triples)`.
pub fn derive_triples_system<L: Component>(
    query: Query<(Entity, &Label, &Element, &Source), (Changed<Element>, With<L>)>,
    mut commands: Commands,
) {
    use std::sync::Arc;

    for (entity, label, element, source) in &query {
        match element.0.value().get_simple_triples() {
            Ok(tripl) => {
                let mut triples: Vec<_> = tripl.iter().map(|x| x.to_owned()).collect();
                swls_core::util::triple::unescape_string_literals(&mut triples, &source.0);
                commands.entity(entity).insert(Triples(Arc::new(triples)));
            }
            Err(e) => {
                tracing::warn!("derive_triples: error for {}: {:?}", label.as_str(), e);
            }
        }
    }
}

#[cfg(test)]
mod escape_tests {
    use swls_core::feature::ParseLabel;
    use swls_core::prelude::*;
    use swls_test_utils::{create_file, setup_world, TestClient};

    fn object_values(source: &str, lang: &str) -> Vec<(String, String)> {
        let (mut world, _) = setup_world(TestClient::new(), crate::setup_world::<TestClient>);
        let entity = create_file(&mut world, source, "http://example.com/ns#", lang, Open);
        world.run_schedule(ParseLabel);
        let triples = world
            .entity(entity)
            .get::<Triples>()
            .expect("triples derived");
        triples
            .0
            .iter()
            .map(|q| (q.predicate.value.to_string(), q.object.value.to_string()))
            .collect()
    }

    fn values_for(values: &[(String, String)], predicate: &str) -> Vec<String> {
        values
            .iter()
            .filter(|(p, _)| p == predicate)
            .map(|(_, o)| o.clone())
            .collect()
    }

    const RDFS_COMMENT: &str = "http://www.w3.org/2000/01/rdf-schema#comment";
    const RDFS_LABEL: &str = "http://www.w3.org/2000/01/rdf-schema#label";

    #[test]
    fn short_string_escapes_are_resolved() {
        let src = r#"@prefix rdfs: <http://www.w3.org/2000/01/rdf-schema#> .
@prefix e: <http://example.org/e#> .
e:p rdfs:comment "First line.\nSecond line, with \"quotes\" and a tab:\tend." .
e:q rdfs:comment """First line.
Second line, with "quotes".""" .
e:r rdfs:label 'single \' quote \\ backslash' .
e:s rdfs:label "unicode \u00e9 and \U0001F600"@en .
"#;
        let values = object_values(src, "turtle");
        assert_eq!(
            values_for(&values, RDFS_COMMENT),
            vec![
                "First line.\nSecond line, with \"quotes\" and a tab:\tend.".to_string(),
                "First line.\nSecond line, with \"quotes\".".to_string(),
            ]
        );
        assert_eq!(
            values_for(&values, RDFS_LABEL),
            vec![
                "single ' quote \\ backslash".to_string(),
                "unicode \u{e9} and \u{1F600}".to_string(),
            ]
        );
    }

    #[test]
    fn escapes_inside_triple_terms_are_resolved() {
        let src = r#"@prefix e: <http://example.org/e#> .
e:s e:p <<( e:a e:b "x\ny" )>> .
"#;
        let (mut world, _) = setup_world(TestClient::new(), crate::setup_world::<TestClient>);
        let entity = create_file(&mut world, src, "http://example.com/ns#", "turtle", Open);
        world.run_schedule(ParseLabel);
        let triples = world.entity(entity).get::<Triples>().expect("triples");
        let object = &triples.0[0].object;
        let parts = object.triple.as_deref().expect("triple term");
        assert_eq!(parts[2].value, "x\ny");
        assert_eq!(
            object.value,
            "<<( <http://example.org/e#a> <http://example.org/e#b> \"x\ny\" )>>"
        );
    }
}
