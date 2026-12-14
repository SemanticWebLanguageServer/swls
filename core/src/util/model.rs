//! Walking the parsed model (`rdf_parsers::model`), RDF 1.2 included.

use rdf_parsers::model::{Annotation, BlankNode, Term, PO};

use super::Spanned;

/// The terms nested directly inside `term`: the items of a collection, the
/// predicates and objects of a `[ … ]` blank node, and the subject, predicate,
/// object (and reifier) of an RDF 1.2 triple term or reified triple.
pub fn child_terms(term: &Term) -> Vec<&Spanned<Term>> {
    let mut out = Vec::new();
    match term {
        Term::Collection(items) => out.extend(items),
        Term::BlankNode(BlankNode::Unnamed(pos, _, _)) => {
            for po in pos {
                out.extend(po_terms(po.value()));
            }
        }
        Term::TripleTerm(t) => out.extend([&t.subject, &t.predicate, &t.object]),
        Term::Reified(r) => {
            out.extend([&r.triple.subject, &r.triple.predicate, &r.triple.object]);
            if let Some(id) = r.reifier.as_ref().and_then(|r| r.value().id.as_ref()) {
                out.push(id);
            }
        }
        _ => {}
    }
    out
}

/// The terms of a predicate-object pair: its predicate, its objects, and the
/// reifiers and annotation blocks after them (RDF 1.2).
pub fn po_terms(po: &PO) -> Vec<&Spanned<Term>> {
    let mut out = vec![&po.predicate];
    out.extend(&po.object);
    for annotation in po.annotations.iter().flatten() {
        match annotation.value() {
            Annotation::Reifier(r) => out.extend(&r.id),
            Annotation::Block(pos) => {
                for po in pos {
                    out.extend(po_terms(po.value()));
                }
            }
        }
    }
    out
}
