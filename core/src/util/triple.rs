use std::{
    borrow::{Borrow, Cow},
    hash::Hash,
    sync::Arc,
};

use bevy_ecs::prelude::*;
use derive_more::{AsMut, AsRef, Deref, DerefMut};
use sophia_api::{
    prelude::{Any, Dataset},
    quad::Quad,
    term::{matcher::TermMatcher, BnodeId, GraphName, IriRef, Term, TermKind, VarName},
    MownStr,
};
use tracing::{debug, instrument};

use crate::{
    components::{PositionComponent, RopeC},
    prelude::DynLang,
    util::{
        ns::{owl, rdfs},
        position_to_offset,
    },
};

/// [`Component`] used to indicate the term type of currently targeted
/// [`Token`](`crate::prelude::Token`) in the Triple.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TripleTarget {
    Subject,
    Predicate,
    Object,
    Graph,
}

/// [`Component`] used to indicate the currently targeted [`MyQuad<'static>`] during a request.
#[derive(Component, Debug)]
pub struct TripleComponent {
    pub triple: MyQuad<'static>,
    pub target: TripleTarget,
}

impl TripleComponent {
    pub fn kind(&self) -> TermKind {
        let target = match self.target {
            TripleTarget::Subject => self.triple.s().kind(),
            TripleTarget::Predicate => self.triple.p().kind(),
            TripleTarget::Object => self.triple.o().kind(),
            TripleTarget::Graph => self
                .triple
                .g()
                .map(|x| x.kind())
                .unwrap_or(sophia_api::term::TermKind::Triple),
        };
        target
    }

    pub fn term(&self) -> Option<&MyTerm<'static>> {
        let target = match self.target {
            TripleTarget::Subject => self.triple.s(),
            TripleTarget::Predicate => self.triple.p(),
            TripleTarget::Object => self.triple.o(),
            TripleTarget::Graph => return None,
        };
        Some(target)
    }
}

/// [`Component`] containing all derived Triples from the documents.
///
/// These triples are used to derive properties and classes and other things.
#[derive(Component, AsRef, Deref, AsMut, DerefMut, Debug)]
pub struct Triples(pub Arc<Vec<MyQuad<'static>>>);

impl Triples {
    pub fn object<'s, S, P>(&'s self, subj: S, pred: P) -> Option<&'s MyTerm<'s>>
    where
        S: TermMatcher + 's,
        P: TermMatcher + 's,
    {
        self.0
            .quads_matching(
                subj,
                pred,
                sophia_api::prelude::Any,
                sophia_api::prelude::Any,
            )
            .flatten()
            .next()
            .map(|x| x.o())
    }

    pub fn objects<'s, S, P>(&'s self, subj: S, pred: P) -> impl Iterator<Item = &'s MyTerm<'s>>
    where
        S: TermMatcher + 's,
        P: TermMatcher + 's,
    {
        self.0
            .quads_matching(
                subj,
                pred,
                sophia_api::prelude::Any,
                sophia_api::prelude::Any,
            )
            .flatten()
            .map(|x| x.o())
    }
}

#[instrument(skip(query, commands))]
pub fn get_current_triple(
    query: Query<
        (Entity, &PositionComponent, &Triples, &RopeC, &DynLang),
        Changed<PositionComponent>,
    >,
    mut commands: Commands,
) {
    for (e, position, triples, rope, lang) in &query {
        commands.entity(e).remove::<TripleComponent>();

        let Some(offset) = position_to_offset(position.0, &rope.0) else {
            debug!("Couldn't transform to an offset");
            continue;
        };

        // First try: the narrowest term the cursor is on. A cursor sits between
        // characters, so a term that ends at the cursor counts too (the term being
        // typed, e.g. `ex:fo|`). Only a term *starting* at the cursor beats it
        // (`ex:a|ex:b`); a wider term containing the cursor encloses the typed
        // one (e.g. the blank node in `[ ex:p 1; sh:| ]`), so narrowest wins.
        // On equal spans a written term beats a blank node: a collection's list
        // nodes share the span of their element (`( ex:a ex:| )`).
        // Triples inside RDF 1.2 triple terms count too: on `ex:b` in
        // `ex:a ex:says <<( ex:b ex:c ex:d )>>`, the cursor is on the subject
        // of `ex:b ex:c ex:d`.
        let quads: Vec<_> = triples.iter().flat_map(|t| t.with_nested()).collect();
        if let Some((target, _, t)) = quads
            .iter()
            .flat_map(|t| {
                [
                    (TripleTarget::Subject, &t.subject, t),
                    (TripleTarget::Predicate, &t.predicate, t),
                    (TripleTarget::Object, &t.object, t),
                ]
            })
            .filter(|(_, term, _)| {
                let span = &term.span;
                span.contains(&offset) || (span.end == offset && span.start < span.end)
            })
            .min_by_key(|(_, term, _)| {
                (
                    term.span.start != offset,
                    term.span.end - term.span.start,
                    term.ty == Some(TermKind::BlankNode),
                )
            })
        {
            tracing::debug!(
                "Narrowest triple at {} Component {:?} {} {:?} {} {:?} {} {:?} .",
                offset,
                target,
                t.subject,
                t.subject.span,
                t.predicate,
                t.predicate.span,
                t.object,
                t.object.span
            );
            commands.entity(e).insert(TripleComponent {
                triple: t.as_ref().clone(),
                target,
            });
        } else {
            let found = triples
                .0
                .iter()
                .filter(|triple| triple.span.start <= offset && offset <= triple.span.end)
                .min_by_key(|x| x.span.end - x.span.start);

            // Fallback: if no triple spans the cursor, use the closest preceding triple
            // (the one whose span.end is greatest but still ≤ offset). This handles the case
            // where the cursor is in predicate or object position but the parser only emitted
            // the preceding complete triple (e.g. after writing a new subject on a new line).
            if let Some(t) = found.or_else(|| {
                triples
                    .0
                    .iter()
                    .filter(|triple| triple.span.end <= offset)
                    .max_by_key(|x| x.span.end)
            }) {
                let object_written = t.object.span.start < t.object.span.end;
                let predicate_written = t.predicate.span.start < t.predicate.span.end;
                let target = if object_written && offset > t.object.span.end {
                    // Cursor is past the object – likely after `;`, starting a new predicate.
                    TripleTarget::Predicate
                } else if predicate_written && offset >= t.predicate.span.end {
                    TripleTarget::Object
                } else if offset >= t.subject.span.end {
                    TripleTarget::Predicate
                } else {
                    lang.default_position()
                };
                tracing::debug!(
                    "Triple at {} Component {:?} {} {:?} {} {:?} {} {:?} .",
                    offset,
                    target,
                    t.subject,
                    t.subject.span,
                    t.predicate,
                    t.predicate.span,
                    t.object,
                    t.object.span
                );
                commands.entity(e).insert(TripleComponent {
                    triple: t.clone(),
                    target,
                });
            } else {
                commands.entity(e).remove::<TripleComponent>();
                debug!("No current triple found");
            }
        }
    }
}

#[derive(Debug, Clone)]
pub struct MyQuad<'a> {
    pub subject: MyTerm<'a>,
    pub predicate: MyTerm<'a>,
    pub object: MyTerm<'a>,
    pub span: std::ops::Range<usize>,
}
impl<'b, 'a> TryFrom<&'b MyQuad<'a>> for oxigraph::model::Quad {
    type Error = ();

    fn try_from(value: &'b MyQuad<'a>) -> std::result::Result<Self, Self::Error> {
        let subject = oxigraph::model::Term::try_from(&value.subject)?;
        let predicate = oxigraph::model::Term::try_from(&value.predicate)?;
        let object = oxigraph::model::Term::try_from(&value.object)?;

        let subject = oxigraph::model::NamedOrBlankNode::try_from(subject).map_err(|_| ())?;
        let predicate = oxigraph::model::NamedNode::try_from(predicate).map_err(|_| ())?;

        Ok(oxigraph::model::Quad::new(
            subject,
            predicate,
            object,
            oxigraph::model::GraphName::default(),
        ))
    }
}

impl<'a> MyQuad<'a> {
    /// This quad in oxigraph's model, in the named graph `graph`. `None` when a
    /// term cannot be represented (e.g. a literal subject).
    pub fn into_oxi_graph(
        &self,
        graph: impl TryInto<oxigraph::model::Term>,
    ) -> Option<oxigraph::model::Quad> {
        let graph = graph.try_into().ok()?;
        let graph = oxigraph::model::NamedOrBlankNode::try_from(graph).ok()?;
        let graph = oxigraph::model::GraphName::from(graph);

        self.into_oxi(Some(graph))
    }

    /// This quad in oxigraph's model, in `graph` (the default graph when
    /// `None`). `None` when a term cannot be represented.
    pub fn into_oxi(
        &self,
        graph: Option<oxigraph::model::GraphName>,
    ) -> Option<oxigraph::model::Quad> {
        let subject = oxigraph::model::Term::try_from(&self.subject).ok()?;
        let predicate = oxigraph::model::Term::try_from(&self.predicate).ok()?;
        let object = oxigraph::model::Term::try_from(&self.object).ok()?;
        let graph = graph.unwrap_or_default();

        let subject = oxigraph::model::NamedOrBlankNode::try_from(subject).ok()?;
        let predicate = oxigraph::model::NamedNode::try_from(predicate).ok()?;

        Some(oxigraph::model::Quad::new(
            subject, predicate, object, graph,
        ))
    }
}

impl<'a> std::fmt::Display for MyQuad<'a> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "{} {} {}. # {:?}",
            self.subject, self.predicate, self.object, self.span
        )
    }
}

impl<'a> MyQuad<'a> {
    /// The subject, predicate and object, each followed by the terms nested
    /// in it when it is an RDF 1.2 triple term.
    pub fn terms(&self) -> Vec<&MyTerm<'a>> {
        let mut out = Vec::new();
        for term in [&self.subject, &self.predicate, &self.object] {
            term.push_nested(&mut out);
        }
        out
    }

    /// This quad, followed by the triples inside its triple terms
    /// (recursively), each spanning the triple term it comes from.
    pub fn with_nested(&self) -> Vec<Cow<'_, MyQuad<'a>>> {
        let mut out = vec![Cow::Borrowed(self)];
        let mut i = 0;
        while i < out.len() {
            let mut inner = Vec::new();
            for term in [&out[i].subject, &out[i].predicate, &out[i].object] {
                if let Some(parts) = &term.triple {
                    let [s, p, o] = &**parts;
                    inner.push(Cow::Owned(MyQuad {
                        subject: s.clone(),
                        predicate: p.clone(),
                        object: o.clone(),
                        span: term.span.clone(),
                    }));
                }
            }
            out.extend(inner);
            i += 1;
        }
        out
    }

    pub fn to_owned(&self) -> MyQuad<'static> {
        MyQuad {
            subject: self.subject.to_owned(),
            predicate: self.predicate.to_owned(),
            object: self.object.to_owned(),
            span: self.span.clone(),
        }
    }
}
impl<'a, 'b> TryFrom<&'b MyTerm<'a>> for oxigraph::model::Term {
    type Error = ();

    fn try_from(value: &'b MyTerm<'a>) -> std::result::Result<Self, Self::Error> {
        use oxigraph::{model as M, model::Term as T};
        let output = match &value.ty {
            Some(TermKind::Iri) => T::NamedNode(M::NamedNode::new(value.as_str()).map_err(|_| ())?),
            Some(TermKind::Literal) => {
                // Check the language first: a language-tagged literal also
                // reports the datatype `rdf:langString`, and storing it as a
                // typed literal would drop its language.
                if let Some(lang) = value.language_tag() {
                    T::Literal(
                        M::Literal::new_language_tagged_literal(
                            value.value.as_ref(),
                            lang.as_str(),
                        )
                        .map_err(|_| ())?,
                    )
                } else if let Some(dt) = value.datatype() {
                    let dt = M::NamedNode::new(dt.as_str()).map_err(|_| ())?;
                    T::Literal(M::Literal::new_typed_literal(value.value.as_ref(), dt))
                } else {
                    T::Literal(M::Literal::new_simple_literal(value.value.as_ref()))
                }
            }
            Some(TermKind::BlankNode) => {
                T::BlankNode(M::BlankNode::new(value.value.as_ref()).map_err(|_| ())?)
            }
            Some(TermKind::Triple) => {
                let [s, p, o] = value.triple.as_deref().ok_or(())?;
                let s = M::NamedOrBlankNode::try_from(T::try_from(s)?).map_err(|_| ())?;
                let p = M::NamedNode::try_from(T::try_from(p)?).map_err(|_| ())?;
                T::Triple(Box::new(M::Triple::new(s, p, T::try_from(o)?)))
            }
            _ => {
                return Err(());
            }
        };
        Ok(output)
    }
}

impl<'a> Quad for MyQuad<'a> {
    type Term = MyTerm<'a>;

    fn s(&self) -> sophia_api::quad::QBorrowTerm<'_, Self> {
        self.subject.borrow_term()
    }

    fn p(&self) -> sophia_api::quad::QBorrowTerm<'_, Self> {
        self.predicate.borrow_term()
    }

    fn o(&self) -> sophia_api::quad::QBorrowTerm<'_, Self> {
        self.object.borrow_term()
    }

    fn g(&self) -> GraphName<sophia_api::quad::QBorrowTerm<'_, Self>> {
        None
    }

    fn to_spog(self) -> sophia_api::quad::Spog<Self::Term> {
        ([self.subject, self.predicate, self.object], None)
    }
}
// pub type MyQuad<'a> = ([MyTerm<'a>; 3], GraphName<MyTerm<'a>>);

#[derive(Debug, Clone, PartialEq, Hash, Eq)]
pub enum TermContext<'a> {
    None,
    DataType(Cow<'a, str>),
    LangTag(Cow<'a, str>),
}
impl<'a> TermContext<'a> {
    pub fn to_owned(&self) -> TermContext<'static> {
        match self {
            TermContext::None => TermContext::None,
            TermContext::DataType(cow) => TermContext::DataType(Cow::Owned(cow.to_string())),
            TermContext::LangTag(cow) => TermContext::LangTag(Cow::Owned(cow.to_string())),
        }
    }
}

#[derive(Debug, Clone, Eq)]
pub struct MyTerm<'a> {
    /// The IRI, blank node label, literal lexical form or variable name. For
    /// an RDF 1.2 triple term, its canonical N-Triples form
    /// (`<<( <s> <p> "o" )>>`), so equal triple terms compare equal.
    pub value: Cow<'a, str>,
    pub ty: Option<TermKind>,
    pub span: std::ops::Range<usize>,
    pub context: TermContext<'a>,
    /// The subject, predicate and object of an RDF 1.2 triple term
    /// (`ty == Some(TermKind::Triple)`); `None` for every other term.
    pub triple: Option<Box<[MyTerm<'a>; 3]>>,
}
impl<'a> PartialOrd for MyTerm<'a> {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(Ord::cmp(self, other))
    }
}
impl<'a> Ord for MyTerm<'a> {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        match self.value.cmp(&other.value) {
            core::cmp::Ordering::Equal => {}
            ord => return ord,
        }
        self.ty.cmp(&other.ty)
    }
}

impl Hash for MyTerm<'_> {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        // Ignore span
        self.value.hash(state);
        self.ty.hash(state);
    }
}

impl PartialEq for MyTerm<'_> {
    fn eq(&self, other: &Self) -> bool {
        // Ignore span
        other.value == self.value && other.ty == self.ty
    }
}

impl<'a> std::fmt::Display for MyTerm<'a> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self.kind() {
            TermKind::Iri => write!(f, "<{}>", self.value),
            TermKind::Literal => write!(f, "\"{}\"", self.value),
            TermKind::BlankNode => write!(f, "_:{}", self.value),
            TermKind::Triple => write!(f, "{}", self.value),
            TermKind::Variable => write!(f, "?{}", self.value),
        }
    }
}

impl<'a> MyTerm<'a> {
    pub fn to_owned(&self) -> MyTerm<'static> {
        let value = Cow::Owned(self.value.to_string());
        MyTerm {
            value,
            ty: self.ty,
            span: self.span.clone(),
            context: self.context.to_owned(),
            triple: self
                .triple
                .as_ref()
                .map(|t| Box::new([t[0].to_owned(), t[1].to_owned(), t[2].to_owned()])),
        }
    }
    pub fn variable<T: Into<Cow<'a, str>>>(value: T, span: std::ops::Range<usize>) -> Self {
        Self {
            value: value.into(),
            ty: TermKind::Variable.into(),
            span,
            context: TermContext::None,
            triple: None,
        }
    }
    pub fn named_node<T: Into<Cow<'a, str>>>(value: T, span: std::ops::Range<usize>) -> Self {
        Self {
            value: value.into(),
            ty: TermKind::Iri.into(),
            span,
            context: TermContext::None,
            triple: None,
        }
    }
    pub fn blank_node<T: Into<Cow<'a, str>>>(value: T, span: std::ops::Range<usize>) -> Self {
        Self {
            value: value.into(),
            ty: TermKind::BlankNode.into(),
            span,
            context: TermContext::None,
            triple: None,
        }
    }
    pub fn literal<T: Into<Cow<'a, str>>>(
        value: T,
        span: std::ops::Range<usize>,
        context: TermContext<'a>,
    ) -> Self {
        Self {
            value: value.into(),
            ty: TermKind::Literal.into(),
            span,
            context,
            triple: None,
        }
    }

    pub fn invalid(span: std::ops::Range<usize>) -> Self {
        Self {
            value: Cow::default(),
            ty: TermKind::Iri.into(),
            span,

            context: TermContext::None,

            triple: None,
        }
    }

    /// An RDF 1.2 triple term `<<( s p o )>>`. It does not assert the triple.
    pub fn triple_term(
        subject: MyTerm<'a>,
        predicate: MyTerm<'a>,
        object: MyTerm<'a>,
        span: std::ops::Range<usize>,
    ) -> Self {
        let value = format!(
            "<<( {} {} {} )>>",
            subject.canonical(),
            predicate.canonical(),
            object.canonical()
        );
        Self {
            value: Cow::Owned(value),
            ty: TermKind::Triple.into(),
            span,
            context: TermContext::None,
            triple: Some(Box::new([subject, predicate, object])),
        }
    }

    /// The term in N-Triples syntax, literals with their datatype or
    /// language tag (used to identify triple terms).
    pub fn canonical(&self) -> String {
        match self.kind() {
            TermKind::Iri => format!("<{}>", self.value),
            TermKind::BlankNode => format!("_:{}", self.value),
            TermKind::Variable => format!("?{}", self.value),
            TermKind::Triple => self.value.to_string(),
            TermKind::Literal => {
                let lexical = self.value.replace('\\', "\\\\").replace('"', "\\\"");
                match &self.context {
                    TermContext::LangTag(tag) => format!("\"{lexical}\"@{tag}"),
                    TermContext::DataType(dt) => format!("\"{lexical}\"^^<{dt}>"),
                    TermContext::None => format!("\"{lexical}\""),
                }
            }
        }
    }

    /// This term and, for a triple term, the terms inside it (recursively).
    pub fn nested(&self) -> Vec<&MyTerm<'a>> {
        let mut out = Vec::new();
        self.push_nested(&mut out);
        out
    }

    fn push_nested<'s>(&'s self, out: &mut Vec<&'s MyTerm<'a>>) {
        out.push(self);
        if let Some(parts) = &self.triple {
            for part in parts.iter() {
                part.push_nested(out);
            }
        }
    }

    pub fn as_str(&'a self) -> &'a str {
        &self.value
    }
}

impl<'a> Term for MyTerm<'a> {
    type BorrowTerm<'x>
        = &'x Self
    where
        Self: 'x;

    fn kind(&self) -> sophia_api::term::TermKind {
        self.ty.unwrap_or(TermKind::Triple)
    }

    fn borrow_term(&self) -> Self::BorrowTerm<'_> {
        self
    }

    fn iri(&self) -> Option<sophia_api::term::IriRef<sophia_api::MownStr<'_>>> {
        self.is_iri()
            .then(|| IriRef::new_unchecked(MownStr::from_ref(&self.value)))
    }

    fn bnode_id(&self) -> Option<sophia_api::term::BnodeId<sophia_api::MownStr<'_>>> {
        self.is_blank_node()
            .then(|| BnodeId::new_unchecked(MownStr::from_ref(&self.value)))
    }

    fn lexical_form(&self) -> Option<sophia_api::MownStr<'_>> {
        self.is_literal().then(|| MownStr::from_ref(&self.value))
    }

    fn datatype(&self) -> Option<sophia_api::term::IriRef<sophia_api::MownStr<'_>>> {
        if !self.is_literal() {
            return None;
        }
        let dt: &str = match &self.context {
            TermContext::DataType(dt) => dt,
            TermContext::LangTag(_) => "http://www.w3.org/1999/02/22-rdf-syntax-ns#langString",
            TermContext::None => "http://www.w3.org/2001/XMLSchema#string",
        };
        Some(IriRef::new_unchecked(MownStr::from_ref(dt)))
    }

    fn language_tag(&self) -> Option<sophia_api::term::LanguageTag<sophia_api::MownStr<'_>>> {
        match &self.context {
            TermContext::LangTag(tag) if self.is_literal() => Some(
                sophia_api::term::LanguageTag::new_unchecked(MownStr::from_ref(tag)),
            ),
            _ => None,
        }
    }

    fn variable(&self) -> Option<sophia_api::term::VarName<sophia_api::MownStr<'_>>> {
        self.is_variable()
            .then(|| VarName::new_unchecked(MownStr::from_ref(&self.value)))
    }

    fn triple(&self) -> Option<[Self::BorrowTerm<'_>; 3]> {
        self.triple.as_deref().map(|[s, p, o]| [s, p, o])
    }

    fn to_triple(self) -> Option<[Self; 3]>
    where
        Self: Sized,
    {
        self.triple.map(|t| *t)
    }
}

impl<'a> Borrow<str> for &MyTerm<'a> {
    fn borrow(&self) -> &str {
        &self.value
    }
}

#[derive(Default, Debug)]
pub struct Triples2<'a> {
    pub base_url: String,
    pub triples: Vec<MyQuad<'a>>,
    pub base: Option<MyTerm<'a>>,
}

impl<'a> Triples2<'a> {
    pub fn to_owned(&self) -> Triples2<'static> {
        let triples = self.triples.iter().map(|q| q.to_owned()).collect();
        let base: Option<MyTerm<'static>> = self.base.as_ref().map(|x| x.to_owned());

        Triples2 {
            base,
            triples,
            base_url: self.base_url.clone(),
        }
    }

    pub fn imports(&self, cb: impl FnMut(IriRef<MownStr<'_>>)) {
        if let Some(ref base) = self.base {
            self.triples
                .quads_matching([base], [owl::imports], Any, Any)
                .flatten()
                .flat_map(|s| s.o().iri())
                .for_each(cb);
        }
    }

    pub fn sub_class_of(&self, mut cb: impl FnMut(IriRef<MownStr<'_>>, IriRef<MownStr<'_>>)) {
        self.triples
            .quads_matching(Any, [rdfs::subClassOf], Any, Any)
            .flatten()
            .flat_map(|s| match (s.s().iri(), s.o().iri()) {
                (Some(s), Some(o)) => Some((s, o)),
                _ => None,
            })
            .for_each(|(x, y)| cb(x, y));
    }
}

impl<'a> std::ops::Deref for Triples2<'a> {
    type Target = Vec<MyQuad<'a>>;

    fn deref(&self) -> &Self::Target {
        &self.triples
    }
}

impl<'a> PartialEq for MyQuad<'a> {
    fn eq(&self, other: &Self) -> bool {
        self.subject == other.subject
            && self.predicate == other.predicate
            && self.object == other.object
    }
}

/// Resolves the escape sequences (`ECHAR` and `UCHAR`) in the string literals
/// of `triples`.
///
/// The Turtle, TriG, SPARQL and N3 parsers keep the lexical form of a string
/// literal as written, so `"a\\nb"` arrives here with a literal backslash
/// and `n`. JSON-LD strings are already unescaped by their parser. A literal
/// is only unescaped when the source text between its quotes is exactly the
/// stored value, which holds for the text syntaxes and not for a JSON-LD
/// string that contained escapes. Literals whose escapes are invalid (for
/// example a surrogate) keep their original value.
pub fn unescape_string_literals(triples: &mut [MyQuad<'static>], source: &str) {
    for quad in triples {
        unescape_term(&mut quad.subject, source);
        unescape_term(&mut quad.predicate, source);
        unescape_term(&mut quad.object, source);
    }
}

fn unescape_term(term: &mut MyTerm<'static>, source: &str) {
    if let Some(parts) = term.triple.as_deref_mut() {
        for part in parts.iter_mut() {
            unescape_term(part, source);
        }
        let [s, p, o] = term.triple.as_deref().expect("triple term parts");
        term.value = Cow::Owned(format!(
            "<<( {} {} {} )>>",
            s.canonical(),
            p.canonical(),
            o.canonical()
        ));
        return;
    }
    if term.ty != Some(TermKind::Literal) || !term.value.contains('\\') {
        return;
    }
    let Some(slice) = source.get(term.span.clone()) else {
        return;
    };
    if quoted_body(slice) != Some(term.value.as_ref()) {
        return;
    }
    if let Ok(unescaped) = rdf_parsers::resolve::unescape_string(&term.value) {
        term.value = Cow::Owned(unescaped);
    }
}

/// The text between the quotes of a string literal token, which may be
/// followed by a language tag or datatype. `None` when `slice` does not
/// start with a quote.
fn quoted_body(slice: &str) -> Option<&str> {
    let bytes = slice.as_bytes();
    let quote = *bytes.first()?;
    if quote != b'"' && quote != b'\'' {
        return None;
    }
    let long = bytes.len() >= 3 && bytes[1] == quote && bytes[2] == quote;
    let delim = if long { 3 } else { 1 };
    let mut i = delim;
    while i < bytes.len() {
        match bytes[i] {
            b'\\' => i += 2,
            b if b == quote => {
                if !long {
                    return Some(&slice[delim..i]);
                }
                if bytes[i..].starts_with(&[quote, quote, quote]) {
                    return Some(&slice[delim..i]);
                }
                i += 1;
            }
            _ => i += 1,
        }
    }
    None
}

#[cfg(test)]
mod triple_term_tests {
    use sophia_api::term::{Term, TermKind};

    use super::{MyQuad, MyTerm};

    fn claim() -> MyTerm<'static> {
        MyTerm::triple_term(
            MyTerm::named_node("http://ex.test/b", 0..1),
            MyTerm::named_node("http://ex.test/c", 2..3),
            MyTerm::literal("x", 4..5, super::TermContext::LangTag("en".into())),
            0..6,
        )
    }

    #[test]
    fn sophia_sees_the_components() {
        let t = claim();
        assert_eq!(Term::kind(&t), TermKind::Triple);
        let [s, p, o] = Term::triple(&t).expect("a triple term");
        assert_eq!(s.as_str(), "http://ex.test/b");
        assert_eq!(p.as_str(), "http://ex.test/c");
        assert_eq!(o.as_str(), "x");
        assert!(Term::triple(&MyTerm::named_node("http://ex.test/b", 0..1)).is_none());
    }

    #[test]
    fn equal_triple_terms_compare_equal_whatever_their_span() {
        let mut other = claim();
        other.span = 10..16;
        assert_eq!(claim(), other);
        assert_eq!(
            claim().as_str(),
            "<<( <http://ex.test/b> <http://ex.test/c> \"x\"@en )>>"
        );
    }

    #[test]
    fn converts_to_an_oxigraph_triple_term() {
        let term = oxigraph::model::Term::try_from(&claim()).expect("convertible");
        let oxigraph::model::Term::Triple(t) = term else {
            panic!("not a triple term: {term:?}");
        };
        assert_eq!(t.predicate.as_str(), "http://ex.test/c");
    }

    #[test]
    fn nested_terms_and_triples() {
        let quad = MyQuad {
            subject: MyTerm::named_node("http://ex.test/a", 0..1),
            predicate: MyTerm::named_node("http://ex.test/says", 1..2),
            object: claim(),
            span: 0..6,
        };
        assert_eq!(quad.terms().len(), 6);
        let nested = quad.with_nested();
        assert_eq!(nested.len(), 2);
        assert_eq!(nested[1].subject.as_str(), "http://ex.test/b");
        assert_eq!(nested[1].span, 0..6);
    }
}
