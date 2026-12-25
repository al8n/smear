//! The orphan rule: a package extends its own definitions.
//!
//! A definition's canonical name is its identity in every program that holds its package. Were
//! another package to extend it, that one name would have a shape for each set of packages it is
//! analyzed beside. So an extension is judged by the package that wrote it, which is the package
//! of the source it is written in, against the package of the definition it extends:
//!
//! - the same package: nothing, from whichever of its modules the extension is written in;
//! - a supplied package's definition, the root's or a dependency's, extended by another package:
//!   refused. That is the root package extending a dependency's type or directive, a dependency
//!   extending another dependency's, and a dependency extending the root package's;
//! - a built-in package's definition, `core`'s, `alloc`'s or `std`'s, a primitive `core`
//!   materialises and a GraphQL built-in the root package replaces among them: allowed only when
//!   the root package wrote the extension and it adds directives and nothing else, which is what
//!   GraphQL's `extend scalar String @x` does. A dependency's extension of a built-in is refused
//!   whatever it adds, since what a built-in means in a program would otherwise depend on the
//!   program's dependencies; and so is one of the root package's that adds a member, an
//!   `implements` entry or a union member.
//!
//! Each refusal is `smear::graphqlx::orphan-extension`, at the extension's target path, with a
//! label at the definition's name unless the definition has no position, as a primitive `core`
//! materialises has none. One refusal is GraphQL's own: the root package's extension that adds
//! more than directives to one of GraphQL's introspection types, the eight meta-types whose origin
//! is `Compat`, keeps GraphQL's code, `smear::schema::introspection-type-extension`, with
//! the schema builder's label and help, at the same place and with the same label.
//!
//! Of the directives the root package may add to a built-in, four may not be among them: `core`'s
//! `@marker`, `@set` and `@map`, which say what a definition is, and `@extern`, which binds a
//! scalar to a host type. A definition's built-in meaning is its own package's to say, and what a
//! built-in is is the language's; `@extern` binds a scalar its own package defines, and a
//! built-in's host type is given by `@repr(for: …)` on the schema alone. Each application of one
//! of the four in the root package's extension of a built-in is refused too, with the same code
//! and label, at the application's path, whether or not the extension adds more than directives,
//! which is another mistake; `@extern`'s with a message and a help of its own. The directive is
//! told by the definition its application resolved to, never by how it is spelled. The test is
//! the one instantiation and binding ask before they give a definition its meaning or its host
//! type: whether the package that wrote the directive wrote the definition. So a GraphQL built-in
//! the root package replaces is the root package's own, and the root package's `@set` on it is no
//! orphan; its `@extern` there is the rule on `@extern`'s use's. An extension the rule refuses
//! whole, a dependency's of a built-in or any package's of another supplied package's definition,
//! is refused once, and its applications are not reported again.
//!
//! The rule judges a definition's extensions as the walk enters the definition. `analyze` walks
//! what the supplied packages wrote, and that is exactly what this judges: the walk enters a
//! definition when a supplied package wrote one of its contributions, and every extension is a
//! supplied package's, since no built-in package writes one. A built-in definition no supplied
//! package extends is not entered, and has no extension to judge.
//!
//! The rule reads the public model and nothing else: the public `SourceMap::written_by`, the
//! package that wrote a contribution. Beside it, `accepted` and `accepts_application` state the
//! rule for the phases that read a definition's contributions before the model is finished, which
//! read the four directives off `core`'s declarations, as `Meanings` says.

use std::{format, string::String};

use crate::graphqlx::{
  ApplicationId, Contribution, Cx, DefId, DefKind, Diagnostic, DiagnosticKind, Model, Origin,
  PackageId, PackageKind, Resolution, SourceMap, Visitor,
  builtin::{CORE, DIRECTIVE},
  code::schema,
  declare::Declarations,
  diagnostic::Excerpt,
  instantiate::binding,
  model::ModelBuilder,
};

use super::{own_contribution, own_in};

/// What the orphan rule accepts of one contribution of a definition, as the module says: what the
/// phases that read a definition's contributions after the rule's judgement, the closure of derived
/// instantiations, its relevance and the growth graph, read of it.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum Accepted {
  /// Refused whole: nothing it writes is read, its applications included.
  Refused,
  /// Accepted whole: everything it writes is read.
  Whole,
  /// The root package's extension of a built-in definition it did not write, adding directives
  /// and nothing else: each of its applications is read, but one of `core`'s `@marker`, `@set`,
  /// `@map` and `@extern`.
  Directives,
}

/// What the orphan rule accepts of `part`, a contribution of `def` of `model`, whose files
/// `sources` holds, as the module says.
///
/// - The definition's own contribution, its first, which is no extension: whole.
/// - An extension the package of the definition's module wrote: whole.
/// - The root package's extension of a built-in package's definition that adds directives and
///   nothing else: its applications but `@marker`, `@set`, `@map` and `@extern`; or whole, when the
///   root package wrote the definition, a GraphQL built-in it replaces, as `own_contribution`
///   finds it.
/// - Any other extension: refused whole.
pub(crate) fn accepted(
  model: &Model,
  sources: &SourceMap,
  def: DefId,
  part: &Contribution<'_>,
) -> Accepted {
  if !part.is_extension() {
    return Accepted::Whole;
  }
  if model.def(def).kind() == DefKind::Alias {
    return Accepted::Refused;
  }
  let home = model.module(model.def(def).module()).package();
  let Some(writer) = sources.written_by(part.location()) else {
    return Accepted::Refused;
  };
  if writer == home {
    return Accepted::Whole;
  }
  let directives_alone =
    part.members().is_empty() && part.implements().is_empty() && part.union_members().is_empty();
  if model.package(home).kind() != PackageKind::BuiltIn
    || writer != model.root_package()
    || !directives_alone
  {
    return Accepted::Refused;
  }
  let definer = own_in(model, sources, def).map(|(_, wrote): (Contribution<'_>, PackageId)| wrote);
  if definer == Some(writer) {
    Accepted::Whole
  } else {
    Accepted::Directives
  }
}

/// The directives that say what a definition is, which the root package's extension of a built-in
/// it did not write may not apply: `core`'s `@marker`, `@set`, `@map` and `@extern`, each `None`
/// when the model holds no such directive.
///
/// The model's built-ins are found when it is finished, and answer nothing before: a phase that
/// reads the predicate, the growth graph and the closure of derived instantiations, reads the four
/// off `core`'s declarations instead, which bind the same definitions.
#[derive(Clone, Copy)]
pub(crate) struct Meanings([Option<DefId>; 4]);

impl Meanings {
  /// The four of a finished model, as its built-ins answer them.
  pub(crate) fn of(model: &Model) -> Self {
    Self(model.builtins().meanings())
  }

  /// The four as `core`'s declarations bind them: what a phase reads before the model is
  /// finished.
  pub(crate) fn declared(declarations: &Declarations<'_, '_>, builder: &ModelBuilder) -> Self {
    let bound = |name: &[u8]| binding(declarations, builder, CORE, DIRECTIVE, name);
    Self([
      bound(b"marker"),
      bound(b"set"),
      bound(b"map"),
      bound(b"extern"),
    ])
  }

  /// Whether `directive` is one of them.
  fn holds(self, directive: DefId) -> bool {
    self.0.contains(&Some(directive))
  }
}

/// Whether the orphan rule accepts `application`, which a contribution it answers `accepted` for
/// writes: none of a refused one, each of a whole one, and each of the root package's extension of
/// a built-in but an application of one of `meanings`. It reads the application's directive alone,
/// which a model holds before it is finished.
pub(crate) fn accepts_application(
  model: &Model,
  meanings: Meanings,
  accepted: Accepted,
  application: ApplicationId,
) -> bool {
  match accepted {
    Accepted::Refused => false,
    Accepted::Whole => true,
    Accepted::Directives => !matches!(
      model.application(application).directive(),
      Resolution::Resolved(directive) if meanings.holds(directive)
    ),
  }
}

/// Reports each extension of a definition that the package that wrote the extension may not
/// extend, and each application of `core`'s `@marker`, `@set`, `@map` or `@extern` in the root
/// package's extension of a built-in it did not write, whether or not the directive could give that
/// kind of definition a meaning. The root package's extension of a meta-type that adds more than
/// directives has GraphQL's code; every other refusal has the orphan rule's.
///
/// It reads a definition's contributions in the `enter_def` hook, and tells an extension from the
/// definition's own contribution by what the model says of each, never by its place among them.
///
/// It says nothing about an extension whose `has_errors()` is set: a phase already refused
/// something in it, and a second diagnostic within it would repeat the phase's.
///
/// It costs one visit of each contribution of each definition the walk enters, and, in the root
/// package's extension of a built-in, one look at each application that extension writes; it keeps
/// nothing between two walks. Its messages quote the definition's own name, the two packages'
/// names and an applied directive's own name, each as an excerpt, so each is bounded whatever the
/// names' lengths, and none quotes a path.
#[derive(Default)]
pub(super) struct OrphanExtension;

impl Visitor for OrphanExtension {
  fn enter_def(&mut self, cx: &mut Cx<'_>, def: DefId) {
    let model = cx.model();
    let sources = cx.sources();
    let definition = model.def(def);
    if definition.kind() == DefKind::Alias {
      return;
    }
    let home = model.module(definition.module()).package();
    let root = model.root_package();
    let kind = DiagnosticKind::OrphanExtension;
    // The package that wrote the definition: the root package for a GraphQL built-in it replaces,
    // though the definition is the built-in's and belongs to the built-in's package.
    let definer =
      own_contribution(cx, def).map(|(_, writer): (Contribution<'_>, PackageId)| writer);
    for part in definition.contributions() {
      if !part.is_extension() || part.has_errors() {
        continue;
      }
      let Some(writer) = sources.written_by(part.location()) else {
        continue;
      };
      if writer == home {
        continue;
      }
      let owner = model.package(home);
      let built_in = owner.kind() == PackageKind::BuiltIn;
      let by_root = writer == root;
      let directives_alone = part.members().is_empty()
        && part.implements().is_empty()
        && part.union_members().is_empty();
      let author = Excerpt(model.package(writer).name().as_bytes());
      let owner = Excerpt(owner.name().as_bytes());
      let name = Excerpt(definition.name().as_bytes());
      let (noun, sigil) = if definition.kind() == DefKind::Directive {
        ("directive", "@")
      } else {
        ("type", "")
      };
      if built_in && by_root {
        // The root package may add directives to a built-in, but none that says what a definition
        // is, unless it wrote the definition: a built-in it replaces is its own.
        if definer != Some(writer) {
          let builtins = model.builtins();
          let host = builtins.r#extern();
          let meanings = [builtins.marker(), builtins.set(), builtins.map(), host];
          for application in part.applications() {
            let applied = model.application(*application);
            let Resolution::Resolved(directive) = applied.directive() else {
              continue;
            };
            if !meanings.contains(&directive) {
              continue;
            }
            // Whether the directive could give this kind of definition a meaning or not: it is
            // refused on every built-in.
            let (message, help): (String, &'static str) = if directive == host {
              (
                format!(
                  "package `{author}` applies `@extern` to the {noun} `{sigil}{name}` of the \
                   built-in package `{owner}`, and a built-in's host type is given by \
                   `@repr(for: …)` on the schema alone"
                ),
                "`@extern` binds a scalar its own package defines: give a built-in its host type \
                 with `extend schema @repr(for: …, lang: …, type: …)`",
              )
            } else {
              let spelled = Excerpt(model.def(directive).name().as_bytes());
              (
                format!(
                  "package `{author}` applies `@{spelled}` to the {noun} `{sigil}{name}` of the \
                   built-in package `{owner}`, and what a built-in is cannot be changed by an \
                   extension"
                ),
                "`@marker`, `@set` and `@map` say what a definition is, and what a built-in is \
                 is the language's to say: remove this directive",
              )
            };
            let mut report = Diagnostic::builder(kind.code(), applied.path_location())
              .severity(kind.severity())
              .message(message)
              .primary_label(kind.title())
              .help(help);
            // A primitive `core` materialises has no position of its own to point at.
            if !definition.location().is_entire() {
              report = report.label(definition.location(), "the definition it extends");
            }
            cx.report(report.build());
          }
        }
        // The one extension of another package's definition that is allowed: the root package's,
        // of a built-in, adding directives alone.
        if directives_alone {
          continue;
        }
      }

      // GraphQL refuses itself what the root package adds to one of its introspection types beside
      // directives, and that refusal keeps GraphQL's code, label and help.
      let introspection = built_in && by_root && definition.origin() == Origin::Compat;
      let (message, help): (String, &'static str) = if !built_in {
        (
          format!(
            "package `{author}` extends the {noun} `{sigil}{name}`, which package `{owner}` \
             defines"
          ),
          "a package extends its own definitions alone, so that a definition is the same in \
           every program that holds it: define a type or a directive of this package's own, or \
           make the change in the package that defines it",
        )
      } else if !by_root {
        (
          format!(
            "package `{author}` extends the {noun} `{sigil}{name}` of the built-in package \
             `{owner}`, which only the root package extends"
          ),
          // The root package may write this extension in its place only when it adds directives
          // alone.
          if directives_alone {
            "only the root package extends a definition of `core`, `alloc` or `std`, and only to \
             add directives: remove this extension, or write it in the root package"
          } else {
            "only the root package extends a definition of `core`, `alloc` or `std`, and only to \
             add directives: remove this extension"
          },
        )
      } else if introspection {
        (
          format!("this extension adds more than directives to the introspection type `{name}`"),
          "an extension may add directives to an introspection type and nothing else; the \
           `__`-prefixed types are the introspection system the specification defines.",
        )
      } else {
        // A GraphQL built-in the root package replaces has the root package's definition for its
        // own contribution, and that definition may write what this extension adds.
        let replaced = definer == Some(root);
        (
          format!(
            "package `{author}` adds more than directives to the {noun} `{sigil}{name}` of the \
             built-in package `{owner}`"
          ),
          if replaced {
            "an extension of a definition of `core`, `alloc` or `std` adds directives and nothing \
             else, and this package's own definition replaces the built-in: write what this one \
             adds in the definition itself"
          } else {
            "an extension of a definition of `core`, `alloc` or `std` adds directives and nothing \
             else: remove what this one adds beside them"
          },
        )
      };
      let builder = if introspection {
        Diagnostic::builder(schema::INTROSPECTION_TYPE_EXTENSION, part.location())
          .primary_label("introspection type extension adds more than directives")
      } else {
        Diagnostic::builder(kind.code(), part.location())
          .severity(kind.severity())
          .primary_label(kind.title())
      };
      let mut report = builder.message(message).help(help);
      // A primitive `core` materialises has no position of its own to point at.
      if !definition.location().is_entire() {
        report = report.label(definition.location(), "the definition it extends");
      }
      cx.report(report.build());
    }
  }
}
