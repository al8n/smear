//! Whether two entries of one generic interface are, or can be, one Rust trait: what rustc's coherence
//! asks of two impls for one type.

use std::{
  collections::{BTreeMap, BTreeSet},
  rc::Rc,
};

use quote::ToTokens;
use smear_compiler::graphqlx::{Def, DefId, DefKind, Diagnostic, TypeExprId};
use syn::{GenericArgument, PathArguments, Type, ext::IdentExt};

use crate::{
  DiagnosticKind, GenCx,
  facts::{TypeKey, canonical_path, unwrap_parens},
  rust_type::Lower,
  types::render::Render,
};

/// How two lists of arguments of one generic interface stand, as the Rust traits they make.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Meet {
  /// One trait, whatever the parameters they name stand for: one impl serves both.
  Same,
  /// One trait for some types in place of those parameters, so Rust refuses two impls (E0119).
  Possible,
  /// Never one.
  Never,
}

/// An argument as rustc compares it.
#[derive(Clone, Debug, PartialEq, Eq)]
enum Term {
  /// The type parameter of this index, of the definition whose entries are compared.
  Param(u32),
  /// Its non-null form, a projection, which rustc cannot read for a type it does not know.
  Projection(u32),
  /// A path, by its key, applied to arguments.
  Path(TypeKey, Vec<Term>),
  /// A type with no name, by what it is, and what it holds.
  Shape(&'static str, Vec<Term>),
  /// Anything else, by its tokens: it may be any type.
  Other(String),
}

/// A list of types as rustc compares two impls by it, with the names of the type parameters that it may
/// use.
#[derive(Clone, Debug)]
pub(crate) struct Side {
  terms: Vec<Term>,
  params: u32,
}

impl Side {
  /// `types`, where `params` are the names of the impl's own type parameters.
  pub(crate) fn read<'t>(params: &[String], types: impl IntoIterator<Item = &'t Type>) -> Self {
    Self {
      terms: types.into_iter().map(|ty| term(params, ty)).collect(),
      params: params.len() as u32,
    }
  }

  /// How it stands to `other`, whose type parameters are other variables unless `shared` says that one
  /// definition wrote both.
  pub(crate) fn meets(&self, other: &Self, shared: bool) -> Meet {
    // One list for one impl, whatever its parameters are called.
    if numbered(&self.terms) == numbered(&other.terms) {
      return Meet::Same;
    }
    let by = if shared { 0 } else { self.params };
    let others: Vec<Term> = other
      .terms
      .iter()
      .map(|term| renamed(term, &mut |index| index + by))
      .collect();
    if unify(&self.terms, &others) {
      Meet::Possible
    } else {
      Meet::Never
    }
  }
}

/// `terms`, with each type parameter numbered as it first appears.
fn numbered(terms: &[Term]) -> Vec<Term> {
  let mut seen: BTreeMap<u32, u32> = BTreeMap::new();
  let mut number = |index| {
    let next = seen.len() as u32;
    *seen.entry(index).or_insert(next)
  };
  let terms = terms.iter();
  terms.map(|term| renamed(term, &mut number)).collect()
}

/// `term`, with each type parameter as `name` has it.
fn renamed(term: &Term, name: &mut impl FnMut(u32) -> u32) -> Term {
  #[cfg(test)]
  crate::steps::tick();
  let mut each = |held: &[Term]| held.iter().map(|held| renamed(held, name)).collect();
  match term {
    Term::Path(key, held) => Term::Path(key.clone(), each(held)),
    Term::Shape(what, held) => Term::Shape(what, each(held)),
    Term::Param(index) => Term::Param(name(*index)),
    Term::Projection(index) => Term::Projection(name(*index)),
    Term::Other(text) => Term::Other(text.clone()),
  }
}

/// How the arguments `left` and `right`, which two entries of `owner` pass to one interface, stand.
/// `None` when a name is missing, which was reported.
pub(crate) fn meet(
  render: &Render<'_>,
  owner: Def<'_>,
  left: &[Rc<Lower>],
  right: &[Rc<Lower>],
) -> Option<Meet> {
  let params: Vec<String> = owner
    .type_params()
    .map(|param| {
      let name = render.names.type_param(owner.id(), param.index())?;
      Some(name.unraw().to_string())
    })
    .collect::<Option<_>>()?;
  let terms = |args: &[Rc<Lower>]| -> Option<Vec<Term>> {
    args
      .iter()
      .map(|arg| Some(term(&params, &render.ty(arg)?)))
      .collect()
  };
  let (left, right) = (terms(left)?, terms(right)?);
  Some(if left == right {
    Meet::Same
  } else if unify(&left, &right) {
    Meet::Possible
  } else {
    Meet::Never
  })
}

/// `ty` as a term. A parameter is found before a path is read by its key: one may be named `u8`.
fn term(params: &[String], ty: &Type) -> Term {
  #[cfg(test)]
  crate::steps::tick();
  let ty = unwrap_parens(ty);
  let other = |tokens: &dyn ToTokens| Term::Other(tokens.to_token_stream().to_string());
  let inner = |ty: &Type| term(params, ty);
  match ty {
    Type::Path(path) if path.qself.is_none() => {
      let path = &path.path;
      if path.leading_colon.is_none()
        && let Some(first) = path.segments.first()
        && first.arguments.is_none()
        && let Some(index) = (0..)
          .zip(params)
          .find_map(|(index, name)| (first.ident.unraw() == name.as_str()).then_some(index))
      {
        return match path.segments.len() {
          1 => Term::Param(index),
          2 if path.segments[1].ident == "NonNull" => Term::Projection(index),
          _ => other(ty),
        };
      }
      let Some(last) = path.segments.last() else {
        return other(ty);
      };
      let earlier = path.segments.iter().rev().skip(1);
      if earlier.clone().any(|segment| !segment.arguments.is_none()) {
        return other(ty);
      }
      let args = match &last.arguments {
        PathArguments::None => Vec::new(),
        PathArguments::AngleBracketed(args) => args
          .args
          .iter()
          .map(|arg| match arg {
            GenericArgument::Type(ty) => inner(ty),
            arg => other(arg),
          })
          .collect(),
        PathArguments::Parenthesized(_) => return other(ty),
      };
      Term::Path(canonical_path(path, 0), args)
    }
    Type::Reference(of) => {
      let what = if of.mutability.is_some() { "&mut" } else { "&" };
      Term::Shape(what, vec![other(&of.lifetime), inner(&of.elem)])
    }
    Type::Slice(of) => Term::Shape("[]", vec![inner(&of.elem)]),
    Type::Array(of) => Term::Shape("[;]", vec![inner(&of.elem), other(&of.len)]),
    Type::Tuple(of) => Term::Shape("()", of.elems.iter().map(inner).collect()),
    _ => other(ty),
  }
}

/// Whether some types in place of the parameters, one for each on both sides, make the two lists one,
/// as far as this reads. What it cannot read may be any type.
fn unify(left: &[Term], right: &[Term]) -> bool {
  let mut bound: BTreeMap<u32, &Term> = BTreeMap::new();
  let mut stack: Vec<(&Term, &Term)> = left.iter().zip(right).collect();
  while let Some((mut left, mut right)) = stack.pop() {
    #[cfg(test)]
    crate::steps::tick();
    while let Term::Param(index) = left
      && let Some(&to) = bound.get(index)
    {
      left = to;
    }
    while let Term::Param(index) = right
      && let Some(&to) = bound.get(index)
    {
      right = to;
    }
    match (left, right) {
      (Term::Other(_) | Term::Projection(_), _) | (_, Term::Other(_) | Term::Projection(_)) => {}
      (Term::Param(one), Term::Param(other)) if one == other => {}
      (Term::Param(index), term) | (term, Term::Param(index)) => {
        if names(&bound, term, *index) {
          return false;
        }
        bound.insert(*index, term);
      }
      (Term::Path(one, left), Term::Path(other, right)) => {
        if one != other {
          return false;
        }
        // A type with a defaulted argument may be written with it or without.
        if left.len() == right.len() {
          stack.extend(left.iter().zip(right));
        }
      }
      (Term::Shape(one, left), Term::Shape(other, right)) => {
        if one != other || left.len() != right.len() {
          return false;
        }
        stack.extend(left.iter().zip(right));
      }
      (Term::Path(..), Term::Shape(..)) | (Term::Shape(..), Term::Path(..)) => return false,
    }
  }
  true
}

/// Whether `term` names the parameter `index`, in a projection too, through what `bound` says that the
/// others stand for: then no type in place of it is `term`.
fn names(bound: &BTreeMap<u32, &Term>, term: &Term, index: u32) -> bool {
  let mut read = BTreeSet::new();
  let mut stack = vec![term];
  while let Some(term) = stack.pop() {
    #[cfg(test)]
    crate::steps::tick();
    match term {
      Term::Param(named) | Term::Projection(named) => {
        if *named == index {
          return true;
        }
        if read.insert(*named) {
          stack.extend(bound.get(named));
        }
      }
      Term::Path(_, held) | Term::Shape(_, held) => stack.extend(held),
      Term::Other(_) => {}
    }
  }
  false
}

/// The entries that are one Rust trait with an earlier one of their definition. Two of an object that
/// can become one are reported: Rust implements a trait once for a type. Two of an interface are two
/// supertraits, which Rust allows.
pub(crate) fn joined(cx: &mut GenCx<'_, '_>) -> BTreeSet<TypeExprId> {
  let (model, tables) = (cx.model(), cx.tables());
  let interfaces = tables.interfaces();
  let mut again = BTreeSet::new();
  for id in interfaces.listing() {
    let def = model.def(id);
    let object = def.kind() == DefKind::Object;
    let render = cx.render();
    // The entries of each generic interface that are traits of their own.
    let mut kept: BTreeMap<DefId, Vec<TypeExprId>> = BTreeMap::new();
    let mut refused = Vec::new();
    for entry in interfaces.listed(id) {
      if model.def(entry.interface).type_params().next().is_none() {
        continue;
      }
      let earlier = kept.entry(entry.interface).or_default();
      let mut met = None;
      for &one in earlier.iter() {
        let (left, right) = (tables.trait_args(one), tables.trait_args(entry.at));
        match meet(&render, def, left, right) {
          Some(Meet::Same) => {
            again.insert(entry.at);
            met = None;
            break;
          }
          Some(Meet::Possible) if object => met = met.or(Some(one)),
          _ => {}
        }
      }
      if !again.contains(&entry.at) {
        earlier.push(entry.at);
      }
      refused.extend(met.map(|one| (one, entry.at)));
    }
    for (one, other) in refused {
      let written = |at| crate::names::spelled(model, at);
      let kind = DiagnosticKind::Unsupported;
      cx.report(
        Diagnostic::builder(kind.code(), model.type_expr(other).location())
          .severity(kind.severity())
          .message(format!(
            "`{}` and `{}` are one Rust trait for some arguments, as far as this check reads, and \
             Rust implements a trait once for a type",
            written(one),
            written(other)
          ))
          .label(model.type_expr(one).location(), "the other entry")
          .help("list the interface once, or with arguments that are never one Rust type")
          .build(),
      );
    }
  }
  again
}
