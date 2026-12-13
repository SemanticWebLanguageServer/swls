use std::collections::HashMap;

use bevy_ecs::prelude::*;

use super::types::{DefinedClass, DefinedProperty};
use crate::{prelude::*, store::Store, util::triple::MyTerm};

pub fn find_classes(
    store: &oxigraph::store::Store,
) -> Option<HashMap<oxigraph::model::NamedNode, DefinedClass>> {
    use oxigraph::{
        model::{Literal, NamedNode},
        sparql::QueryResults,
    };

    let mut definitions = HashMap::new();
    if let QueryResults::Solutions(solutions) =
        crate::store::union_query(include_str!("../../queries/class_definitions.sparql"))?
            .on_store(store)
            .execute()
            .ok()?
    {
        for solution in solutions.flatten() {
            let Some(class) = solution.get("class") else {
                continue;
            };
            let title = solution.get("title");
            let description = solution.get("description");

            if let (Ok(class),) = (NamedNode::try_from(class.clone()),) {
                let v = definitions
                    .entry(class.clone())
                    .or_insert_with(|| DefinedClass {
                        term: MyTerm::named_node(class.as_str(), 0..0).to_owned(),
                        locations: std::collections::HashSet::new(),
                        titles: Default::default(),
                        descriptions: Default::default(),
                    });

                if let Some(title) = title.and_then(|x| Literal::try_from(x.clone()).ok()) {
                    v.titles.insert(title.value(), title.language());
                }

                if let Some(description) =
                    description.and_then(|x| Literal::try_from(x.clone()).ok())
                {
                    v.descriptions
                        .insert(description.value(), description.language());
                }
            }
        }
    }

    Some(definitions)
}

pub fn find_properties(store: &oxigraph::store::Store) -> Option<HashMap<String, DefinedProperty>> {
    use oxigraph::{
        model::{Literal, NamedNode},
        sparql::QueryResults,
    };

    let mut definitions = HashMap::new();
    if let QueryResults::Solutions(solutions) =
        crate::store::union_query(include_str!("../../queries/property_definitions.sparql"))?
            .on_store(store)
            .execute()
            .ok()?
    {
        for solution in solutions.flatten() {
            let Some(class) = solution.get("property") else {
                continue;
            };
            let title = solution.get("title");
            let description = solution.get("description");

            let range = solution
                .get("range")
                .and_then(|r| NamedNode::try_from(r.clone()).ok())
                .map(|r| MyTerm::named_node(r.as_str(), 0..0).to_owned());
            let domain = solution
                .get("domain")
                .and_then(|r| NamedNode::try_from(r.clone()).ok())
                .map(|r| MyTerm::named_node(r.as_str(), 0..0).to_owned());

            if let (Ok(class),) = (NamedNode::try_from(class.clone()),) {
                let v = definitions
                    .entry(class.as_str().to_string())
                    .or_insert_with(|| DefinedProperty {
                        term: MyTerm::named_node(class.as_str(), 0..0).to_owned(),
                        locations: std::collections::HashSet::new(),
                        titles: Default::default(),
                        descriptions: Default::default(),
                        ranges: std::collections::HashSet::new(),
                        domains: std::collections::HashSet::new(),
                    });

                if let Some(title) = title.and_then(|x| Literal::try_from(x.clone()).ok()) {
                    v.titles.insert(title.value(), title.language());
                }

                if let Some(description) =
                    description.and_then(|x| Literal::try_from(x.clone()).ok())
                {
                    v.descriptions
                        .insert(description.value(), description.language());
                }
                if let Some(domain) = domain {
                    v.domains.insert(domain);
                }

                if let Some(range) = range {
                    v.ranges.insert(range);
                }
            }
        }
    }

    Some(definitions)
}

/// Recompute [`Ontologies`] whenever the store changed (see [`load_store`] and
/// [`Revisions::store`]), and bump [`Revisions::ontologies`].
///
/// [`load_store`]: crate::store::load_store
pub fn derive_ontologies(
    store: Res<Store>,
    mut resource: ResMut<Ontologies>,
    mut hierarchy: ResMut<TypeHierarchy>,
    mut revisions: ResMut<Revisions>,
    mut seen: Local<Seen>,
) {
    if seen.update(revisions.store) {
        revisions.ontologies += 1;
        let hierarchy_before = hierarchy.size();
        if let Some(classes) = find_classes(&store.0) {
            tracing::debug!("Derive {} classes", classes.len());
            resource.classes = classes;
        }

        if let Some(properties) = find_properties(&store.0) {
            tracing::debug!("Derive {} properties", properties.len());
            for p in properties.values() {
                for domain in &p.domains {
                    let _ = hierarchy.get_id(domain.as_str());
                }

                for range in &p.ranges {
                    let _ = hierarchy.get_id(range.as_str());
                }
            }

            resource.properties = properties;
        }
        if hierarchy.size() != hierarchy_before {
            revisions.hierarchy += 1;
        }
    }
}

#[cfg(test)]
mod tests {
    use std::{collections::BTreeSet, sync::Arc};

    use super::*;
    use crate::{
        components::Label,
        lsp_types::Url,
        util::triple::{MyQuad, TermContext, Triples},
    };

    const RDF: &str = "http://www.w3.org/1999/02/22-rdf-syntax-ns#";
    const RDFS: &str = "http://www.w3.org/2000/01/rdf-schema#";
    const OWL: &str = "http://www.w3.org/2002/07/owl#";

    /// A term: `_:x` is a blank node, `"x"` a literal, anything else an IRI.
    fn term(t: &str) -> MyTerm<'static> {
        if let Some(b) = t.strip_prefix("_:") {
            MyTerm::blank_node(b.to_string(), 0..0)
        } else if let Some(l) = t.strip_prefix('"') {
            MyTerm::literal(l.trim_end_matches('"').to_string(), 0..0, TermContext::None)
        } else {
            MyTerm::named_node(t.to_string(), 0..0)
        }
    }

    fn load(store: &Store, url: &str, triples: &[[String; 3]]) {
        let quads = triples
            .iter()
            .map(|[s, p, o]| MyQuad {
                subject: term(s),
                predicate: term(p),
                object: term(o),
                span: 0..0,
            })
            .collect();
        store.load_document(&Label(Url::parse(url).unwrap()), &Triples(Arc::new(quads)));
    }

    /// `subject predicate [ owl:unionOf ( members ) ]`, with blank nodes
    /// numbered from `_:b1` as the parsers do in every document.
    fn union(subject: &str, predicate: &str, members: &[&str]) -> Vec<[String; 3]> {
        let mut out = vec![
            [subject.into(), format!("{RDFS}{predicate}"), "_:b1".into()],
            ["_:b1".into(), format!("{OWL}unionOf"), "_:b2".into()],
        ];
        for (i, m) in members.iter().enumerate() {
            let node = format!("_:b{}", i + 2);
            let rest = if i + 1 == members.len() {
                format!("{RDF}nil")
            } else {
                format!("_:b{}", i + 3)
            };
            out.push([node.clone(), format!("{RDF}first"), m.to_string()]);
            out.push([node, format!("{RDF}rest"), rest]);
        }
        out
    }

    fn property(p: &str) -> Vec<[String; 3]> {
        vec![
            [p.into(), format!("{RDF}type"), format!("{RDF}Property")],
            [p.into(), format!("{RDFS}label"), "\"label\"".into()],
        ]
    }

    fn terms(set: &std::collections::HashSet<MyTerm<'static>>) -> BTreeSet<String> {
        set.iter().map(|t| t.as_str().to_string()).collect()
    }

    fn set(items: &[&str]) -> BTreeSet<String> {
        items.iter().map(|s| s.to_string()).collect()
    }

    /// Blank nodes of different documents must stay apart in the store,
    /// even when the documents use the same labels (#46).
    #[test]
    fn union_domains_of_different_documents_do_not_mix() {
        let store = Store(oxigraph::store::Store::new().unwrap());
        let mut a = property("http://example.org/a#p");
        a.extend(union(
            "http://example.org/a#p",
            "domain",
            &["http://example.org/a#A", "http://example.org/a#B"],
        ));
        let mut b = property("http://example.org/b#q");
        b.extend(union(
            "http://example.org/b#q",
            "domain",
            &["http://example.org/b#C", "http://example.org/b#D"],
        ));
        load(&store, "file:///a.ttl", &a);
        load(&store, "file:///b.ttl", &b);

        let properties = find_properties(&store.0).unwrap();
        assert_eq!(
            terms(&properties["http://example.org/a#p"].domains),
            set(&["http://example.org/a#A", "http://example.org/a#B"])
        );
        assert_eq!(
            terms(&properties["http://example.org/b#q"].domains),
            set(&["http://example.org/b#C", "http://example.org/b#D"])
        );
    }

    /// A union range is kept when the domain is a union too (#47).
    #[test]
    fn union_range_is_kept_next_to_a_union_domain() {
        let store = Store(oxigraph::store::Store::new().unwrap());
        let p = "http://example.org/c#both";
        let mut doc = property(p);
        doc.extend(union(
            p,
            "domain",
            &["http://example.org/c#A", "http://example.org/c#B"],
        ));
        // The range's blank nodes need labels of their own within the document.
        doc.extend(
            union(
                p,
                "range",
                &["http://example.org/c#C", "http://example.org/c#D"],
            )
            .into_iter()
            .map(|t| t.map(|x| x.replace("_:b", "_:r"))),
        );
        load(&store, "file:///c.ttl", &doc);

        let properties = find_properties(&store.0).unwrap();
        assert_eq!(
            terms(&properties[p].domains),
            set(&["http://example.org/c#A", "http://example.org/c#B"])
        );
        assert_eq!(
            terms(&properties[p].ranges),
            set(&["http://example.org/c#C", "http://example.org/c#D"])
        );
    }
}
