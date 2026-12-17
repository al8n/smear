//! The base's own package (design §2.4, §9): which of a model's definitions are the base's, that
//! they mean what the base wrote, and what `@rust` says.
//!
//! # Identity
//!
//! The base's definitions are the ones its own file defines, the file the generator's options name
//! in the form they say: in the Package form the one file of the package named
//! [`BaseNames::package`](crate::BaseNames::package), and in the File form the root package's file
//! at [`BaseNames::file`](crate::BaseNames::file), wherever the layout places that file's module.
//! An application is `@rust` or `@default` if and only if it resolves to one of those definitions,
//! compared by id. A name is never looked up, so a module of the root package that defines its own
//! `@rust`, or that reaches the base's through a path of its own, changes nothing. A schema that
//! holds the base's text at another path is read as one without the base.

use smear_compiler::graphqlx::{
  Cx, DefId, DefKind, Diagnostic, MemberId, Model, PackageKind, Primitive, SourceMap, TyKind,
};

use crate::{BaseForm, CodegenOptions, DiagnosticKind};

mod rust_attr;

#[cfg_attr(not(test), expect(unused_imports, reason = "B1 reads names by place"))]
pub(crate) use rust_attr::Place;
pub(crate) use rust_attr::RustAttrs;

/// The base's definitions, found in the model by the identity of the file that defines them.
///
/// Each is absent when the schema was analyzed without the base's file at the path the options
/// name: it defines none of them.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct Lookups {
  /// `@rust`.
  pub(crate) rust: Option<DefId>,
  /// `@default`.
  pub(crate) default: Option<DefId>,
  /// `DefaultLiteral`, the type of `@default`'s argument.
  pub(crate) literal: Option<DefId>,
}

impl Lookups {
  /// The definitions the base's file defines, under the names `options` give them, the file found
  /// by its package and its path, as the module's docs say.
  pub(crate) fn find(model: &Model, sources: &SourceMap, options: &CodegenOptions) -> Self {
    let mut found = Self {
      rust: None,
      default: None,
      literal: None,
    };
    let names = options.base_names();
    let package = match options.base_form() {
      BaseForm::Package => model.packages().into_iter().find(|&package| {
        let info = model.package(package);
        info.kind() == PackageKind::Dependency && info.name() == names.package()
      }),
      BaseForm::File => Some(model.root_package()),
    };
    let Some(package) = package else {
      return found;
    };
    let Some(file) = model
      .package(package)
      .sources()
      .into_iter()
      .find(|&source| sources.source(source).path() == names.file())
    else {
      return found;
    };
    for id in model.defs() {
      let def = model.def(id);
      if def.location().source() != file.get() {
        continue;
      }
      let slot = match def.kind() {
        DefKind::Directive if def.name() == names.rust() => &mut found.rust,
        DefKind::Directive if def.name() == names.default_directive() => &mut found.default,
        DefKind::Scalar if def.name() == names.default_literal() => &mut found.literal,
        _ => continue,
      };
      slot.get_or_insert(id);
    }
    found
  }
}

/// Stage 1's first step: checks that the base's definitions mean what the base wrote. Each argument
/// of `@rust` and of `@default` must name the type the base's text names: the built-in `string` or
/// `bool`, or `DefaultLiteral`, the base's own scalar. An argument whose type names another
/// definition is `smear::codegen::model-error`, at that definition, which stands in the type's
/// place, once for each such definition; an argument whose type is a list or a type parameter is
/// one at the argument.
///
/// The base names the built-ins by their paths, `^::alloc::string` and `^::core::bool`, which no
/// scope shadows, so a schema meets this only when it holds, at the base's path, the base's text
/// with other spellings.
pub(crate) fn verify(cx: &mut Cx<'_>, lookups: Lookups) {
  let model = cx.model();
  let builtins = model.builtins();
  let string = Some(builtins.string());
  let boolean = builtins.primitive(Primitive::Bool);
  let mut takes: Vec<(MemberId, Option<DefId>)> = Vec::new();
  if let Some(rust) = lookups.rust {
    for argument in model.def(rust).arguments() {
      let expected = match model.member(argument).name() {
        "viaConst" | "copy" | "literalConst" | "collection" => boolean,
        _ => string,
      };
      takes.push((argument, expected));
    }
  }
  if let Some(default) = lookups.default {
    for argument in model.def(default).arguments() {
      takes.push((argument, lookups.literal));
    }
  }
  let kind = DiagnosticKind::ModelError;
  let help = "smear-codegen reads an argument of `@rust` or `@default` only as the base wrote it: \
              give this definition another name, or let the base's own text stand at its path";
  let mut reported: Vec<DefId> = Vec::new();
  for (argument, expected) in takes {
    let member = model.member(argument);
    // An argument with no type, or with the unresolved one, lies within an error the analysis
    // reported.
    let Some(written) = member.ty() else {
      continue;
    };
    let found = match model.ty(model.type_expr(written).ty()).kind() {
      TyKind::Named(named) => Some(named.def()),
      TyKind::Unresolved => continue,
      _ => None,
    };
    let directive = model.def(member.owner()).name();
    match found {
      Some(found) if Some(found) == expected || reported.contains(&found) => {}
      // A definition stands in the type's place: the error is that definition's.
      Some(found) => {
        reported.push(found);
        let shadowing = model.def(found);
        cx.report(
          Diagnostic::builder(kind.code(), shadowing.location())
            .severity(kind.severity())
            .message(format!(
              "the argument `{}` of the base's `@{directive}` names this definition, `{}`, in \
               place of the type the base wrote",
              member.name(),
              shadowing.name()
            ))
            .label(member.location(), "the base's argument")
            .help(help)
            .build(),
        );
      }
      // A list, or a type parameter: no definition stands in the place, and the error is the
      // argument's own.
      None => cx.report(
        Diagnostic::builder(kind.code(), member.location())
          .severity(kind.severity())
          .message(format!(
            "the argument `{}` of the base's `@{directive}` has a type the base did not write",
            member.name()
          ))
          .help(
            "smear-codegen reads an argument of `@rust` or `@default` only as the base wrote it: \
             let the base's own text stand at its path",
          )
          .build(),
      ),
    }
  }
}

#[cfg(test)]
mod tests;
