//! What states each fact of each record, and the reports of two statements that differ.

use std::{collections::BTreeMap, fmt};

use quote::ToTokens;
use smear_compiler::graphqlx::{Collection, Def, Diagnostic};
use syn::ExprPath;
use tokora::diagnostic::Location;
use vitrina_codegen::PinnedView;

use super::{TypeInfo, TypeKey, canonical, canonical_expr_path};
use crate::{DiagnosticKind, types::compact};

/// Who states a fact.
#[derive(Clone, Copy)]
pub(super) enum Origin<'m> {
  /// The base's table.
  Base,
  /// The run's plan.
  Plan,
  /// The `@rust` on the scalar of this name.
  Schema(&'m str),
  /// The options' `TypeFacts`.
  Api,
}

impl fmt::Display for Origin<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      Self::Base => f.write_str("the base"),
      Self::Plan => f.write_str("this run's plan"),
      Self::Schema(scalar) => write!(f, "the `@rust` on `{scalar}`"),
      Self::Api => f.write_str("the Rust API"),
    }
  }
}

/// One fact of a Rust type.
#[allow(
  clippy::large_enum_variant,
  reason = "a fact is made once for each statement, and lives as long as the table is built"
)]
pub(super) enum Fact {
  /// It views by copy.
  Copy,
  /// It views through a function, a `const fn` when the flag is set.
  View(PinnedView, bool),
  /// Its literal constructor, a `const fn` when the flag is set.
  Literal(ExprPath, bool),
  /// The collection it is.
  Collection(Collection),
  /// Whether it implements `Default`.
  Default(bool),
}

/// What a fact is a fact of: a record holds one of each.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(super) enum Slot {
  View,
  Literal,
  Collection,
  Default,
}

impl Fact {
  /// What it is a fact of. By copy and through a view are two values of one.
  pub(super) const fn slot(&self) -> Slot {
    match self {
      Self::Copy | Self::View(..) => Slot::View,
      Self::Literal(..) => Slot::Literal,
      Self::Collection(_) => Slot::Collection,
      Self::Default(_) => Slot::Default,
    }
  }

  /// Whether both say the same.
  pub(super) fn same(&self, other: &Self) -> bool {
    match (self, other) {
      (Self::Copy, Self::Copy) => true,
      (Self::View(view, is_const), Self::View(theirs, their_const)) => {
        canonical(view.ty()) == canonical(theirs.ty())
          && canonical_expr_path(view.func()) == canonical_expr_path(theirs.func())
          && is_const == their_const
      }
      (Self::Literal(path, is_const), Self::Literal(theirs, their_const)) => {
        canonical_expr_path(path) == canonical_expr_path(theirs) && is_const == their_const
      }
      (Self::Collection(collection), Self::Collection(theirs)) => collection == theirs,
      (Self::Default(default), Self::Default(theirs)) => default == theirs,
      _ => false,
    }
  }

  /// Writes the fact on `info`.
  pub(super) fn record(&self, info: &mut TypeInfo) {
    match self {
      Self::Copy => info.copy = true,
      Self::View(view, is_const) => {
        info.view = Some(view.clone());
        info.view_const = *is_const;
      }
      Self::Literal(path, is_const) => {
        info.literal = Some(path.clone());
        info.literal_const = *is_const;
      }
      Self::Collection(collection) => info.collection = Some(*collection),
      Self::Default(default) => info.default = *default,
    }
  }

  /// The argument of `at`, this fact's, that says what differs from `other`.
  pub(super) fn argument(&self, at: Arguments, other: &Self) -> Location {
    match (self, other) {
      (Self::View(view, _), Self::View(theirs, _)) => {
        if canonical(view.ty()) != canonical(theirs.ty()) {
          at.main
        } else if canonical_expr_path(view.func()) != canonical_expr_path(theirs.func()) {
          at.function
        } else {
          at.constness
        }
      }
      (Self::Literal(path, _), Self::Literal(theirs, _))
        if canonical_expr_path(path) == canonical_expr_path(theirs) =>
      {
        at.constness
      }
      _ => at.main,
    }
  }
}

impl fmt::Display for Fact {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    let printed = |tokens: &dyn ToTokens| compact(&tokens.to_token_stream().to_string());
    let constness = |is_const: bool| if is_const { ", a `const fn`" } else { "" };
    match self {
      Self::Copy => f.write_str("it views by copy"),
      Self::View(view, is_const) => write!(
        f,
        "it views as `{}` through `{}`{}",
        printed(view.ty()),
        printed(view.func()),
        constness(*is_const)
      ),
      Self::Literal(path, is_const) => write!(
        f,
        "a literal of it is built by `{}`{}",
        printed(path),
        constness(*is_const)
      ),
      Self::Collection(Collection::Map) => f.write_str("it is a map"),
      Self::Collection(Collection::Set) => f.write_str("it is a set"),
      Self::Collection(_) => f.write_str("it is a collection"),
      Self::Default(true) => f.write_str("it is `Default`"),
      Self::Default(false) => f.write_str("it is not `Default`"),
    }
  }
}

/// Where the arguments of one fact of the schema stand.
#[derive(Clone, Copy)]
pub(super) struct Arguments {
  /// `view`, `copy`, `literal` or `collection`.
  pub(super) main: Location,
  /// `via`.
  pub(super) function: Location,
  /// `viaConst` or `literalConst`, and the function's argument when neither is written.
  pub(super) constness: Location,
}

impl Arguments {
  /// Those of a fact that one argument states.
  pub(super) const fn one(at: Location) -> Self {
    Self {
      main: at,
      function: at,
      constness: at,
    }
  }
}

/// A fact as it was stated.
pub(super) struct Stated<'m> {
  pub(super) fact: Fact,
  pub(super) origin: Origin<'m>,
  /// Where the schema states it.
  pub(super) at: Option<Arguments>,
}

impl<'m> Stated<'m> {
  /// A fact the schema states at `at`.
  pub(super) const fn schema(fact: Fact, origin: Origin<'m>, at: Arguments) -> Self {
    Self {
      fact,
      origin,
      at: Some(at),
    }
  }
}

/// Each fact that each record states, with who states it.
pub(super) type Ledger<'m> = BTreeMap<(TypeKey, Slot), Stated<'m>>;

/// Enters in `ledger` what `info`, the record of `key` by `origin`, the base or the plan, states:
/// its view or its `Copy`, its constructor, its collection, and `Default`, which the base states
/// both ways and the plan when it is so.
pub(super) fn enter(
  ledger: &mut Ledger<'_>,
  key: &TypeKey,
  info: &TypeInfo,
  origin: Origin<'static>,
) {
  let view = match &info.view {
    Some(view) => Some(Fact::View(view.clone(), info.view_const)),
    None => info.copy.then_some(Fact::Copy),
  };
  let literal = info
    .literal
    .as_ref()
    .map(|path| Fact::Literal(path.clone(), info.literal_const));
  let collection = info.collection.map(Fact::Collection);
  let default =
    (info.default || matches!(origin, Origin::Base)).then_some(Fact::Default(info.default));
  for fact in [view, literal, collection, default].into_iter().flatten() {
    let slot = (key.clone(), fact.slot());
    ledger.insert(
      slot,
      Stated {
        fact,
        origin,
        at: None,
      },
    );
  }
}

/// The report of `new` and `old`, two facts of the type written `ty` that differ: at the schema's
/// argument, the later of two, and at `package` when neither is the schema's.
pub(super) fn conflict(
  ty: &str,
  old: &Stated<'_>,
  new: &Stated<'_>,
  package: Location,
) -> Diagnostic {
  let (at, earlier) = match (new.at, old.at) {
    (Some(at), earlier) => (
      new.fact.argument(at, &old.fact),
      earlier.map(|earlier| old.fact.argument(earlier, &new.fact)),
    ),
    (None, Some(at)) => (old.fact.argument(at, &new.fact), None),
    (None, None) => (package, None),
  };
  let help = if matches!(old.origin, Origin::Base) {
    format!("the base records this for `{ty}` already: leave the argument out")
  } else {
    format!(
      "give each scalar a Rust type of its own, a newtype: a fact belongs to the Rust type, so \
       every scalar on `{ty}` shares it"
    )
  };
  let kind = DiagnosticKind::FactConflict;
  let mut report = Diagnostic::builder(kind.code(), at)
    .severity(kind.severity())
    .message(format!(
      "two facts of `{ty}` differ: {}, by {}, and {}, by {}",
      new.fact, new.origin, old.fact, old.origin
    ))
    .help(help);
  if let Some(earlier) = earlier {
    report = report.label(earlier, "recorded here");
  }
  report.build()
}

/// The report of facts that differ for the type `text`, which the plan holds `def` as: from those
/// it gives with `earlier`, or, with none, from the base's own.
pub(super) fn held_conflict(def: Def<'_>, earlier: Option<Def<'_>>, text: &str) -> Diagnostic {
  let kind = DiagnosticKind::FactConflict;
  let report = Diagnostic::builder(kind.code(), def.location()).severity(kind.severity());
  match earlier {
    Some(earlier) => report
      .message(format!(
        "`{}` and `{}` are both held as `{text}`, and the plan knows two different things of it",
        earlier.name(),
        def.name()
      ))
      .label(earlier.location(), "held as it too")
      .help("give the type the same `TypeInfo` wherever the plan holds it"),
    None => report
      .message(format!(
        "`{}` is held as `{text}`, and the plan knows other things of it than the base",
        def.name()
      ))
      .help("hold it with no `TypeInfo`: the base knows this type"),
  }
  .build()
}
