use bevy_ecs::prelude::*;
use tracing::debug;

use crate::prelude::*;

/// Shared Oxigraph store holding the triples of every background (not [`Open`])
/// document.
///
/// Each document is loaded into its own named graph, named after its [`Label`],
/// so a document can be replaced or removed without leaving stale triples
/// behind. Queries must therefore treat the default graph as the union of all
/// graphs (see [`union_query`]).
#[derive(Resource)]
pub struct Store(pub oxigraph::store::Store);

impl Store {
    fn graph_name(label: &Label) -> Option<oxigraph::model::GraphName> {
        oxigraph::model::NamedNode::new(label.as_str())
            .ok()
            .map(oxigraph::model::GraphName::NamedNode)
    }

    /// Replace the triples loaded for `label` with `triples`.
    pub fn load_document(&self, label: &Label, triples: &Triples) {
        self.remove_document(label);
        let Some(graph) = Self::graph_name(label) else {
            return;
        };
        let scope = blank_node_scope(label);
        let mut loader = self.0.bulk_loader();
        let _ = loader.load_quads(
            triples
                .0
                .iter()
                .flat_map(|x| x.into_oxi(Some(graph.clone())))
                .map(|quad| scope_blank_nodes(quad, &scope)),
        );
        let _ = loader.commit();
        debug!("Loaded {} triples from {}", triples.len(), label.as_str());
    }

    /// Drop every triple that was loaded for `label`.
    pub fn remove_document(&self, label: &Label) {
        if let Some(graph) = Self::graph_name(label) {
            let _ = self.0.clear_graph(graph.as_ref());
        }
    }
}

/// A blank-node label prefix unique to the document `label`.
///
/// Blank-node labels are local to a document (and the parsers number them
/// from zero in every document), but queries see the union of all graphs,
/// where equal labels would be one node: `_:b1` of one ontology would merge
/// with `_:b1` of every other, joining unrelated `owl:unionOf` lists and
/// restrictions, which is wrong and can make queries explode.
fn blank_node_scope(label: &Label) -> String {
    use std::hash::{Hash, Hasher};
    let mut hasher = std::collections::hash_map::DefaultHasher::new();
    label.as_str().hash(&mut hasher);
    format!("d{:016x}_", hasher.finish())
}

/// `quad` with its blank nodes renamed into the document's `scope`.
fn scope_blank_nodes(mut quad: oxigraph::model::Quad, scope: &str) -> oxigraph::model::Quad {
    use oxigraph::model::{BlankNode, NamedOrBlankNode, Term};
    let scoped = |b: &BlankNode| {
        BlankNode::new(format!("{scope}{}", b.as_str())).unwrap_or_else(|_| b.clone())
    };
    if let NamedOrBlankNode::BlankNode(b) = &quad.subject {
        quad.subject = NamedOrBlankNode::BlankNode(scoped(b));
    }
    if let Term::BlankNode(b) = &quad.object {
        quad.object = Term::BlankNode(scoped(b));
    }
    quad
}

/// Parse `query` so that its default graph is the union of all named graphs in
/// the [`Store`], i.e. it sees the triples of every loaded document.
pub fn union_query(query: &str) -> Option<oxigraph::sparql::PreparedSparqlQuery> {
    let mut prepared = oxigraph::sparql::SparqlEvaluator::new()
        .parse_query(query)
        .ok()?;
    prepared.dataset_mut().set_default_graph_as_union();
    Some(prepared)
}

/// (Re)load the triples of every background document whose triples changed.
///
/// The document's previous triples are removed first, so a document that is
/// re-fetched, replaced or edited on disk never accumulates stale data.
pub fn load_store(
    query: Query<(&Triples, &Label), (Changed<Triples>, Without<Open>)>,
    store: Res<Store>,
    mut revisions: ResMut<Revisions>,
) {
    if !query.is_empty() {
        revisions.store += 1;
    }
    for (t, label) in &query {
        store.load_document(label, t);
    }
}
