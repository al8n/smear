//! The base's own package (design §2.4, §9): where `@rust` and `@default` are found in a model, and
//! what `@rust` says.

use smear_compiler::graphqlx::{DefId, Model, Namespace};

use crate::{BaseForm, CodegenOptions};

mod rust_attr;

#[cfg_attr(not(test), expect(unused_imports, reason = "B1 reads names by place"))]
pub(crate) use rust_attr::Place;
pub(crate) use rust_attr::RustAttrs;

/// The base's directive definitions, found in the model under the generator's own form and names.
///
/// Either is absent when the schema was analyzed without the base: it defines neither.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct Lookups {
  /// `@rust`.
  pub(crate) rust: Option<DefId>,
  /// `@default`.
  pub(crate) default: Option<DefId>,
}

impl Lookups {
  /// The directives `options` names, found by canonical name: `@^::{package}::{rust}` in the
  /// package form, and `@^::{root package}::{rust}` in the file form, which has no package of its
  /// own (design §9).
  pub(crate) fn find(model: &Model, options: &CodegenOptions) -> Self {
    let names = options.base_names();
    let package = match options.base_form() {
      BaseForm::Package => names.package(),
      BaseForm::File => model.package(model.root_package()).name(),
    };
    let find = |name: &str| model.lookup(Namespace::Directive, format!("@^::{package}::{name}"));
    Self {
      rust: find(names.rust()),
      default: find(names.default_directive()),
    }
  }
}

#[cfg(test)]
mod tests;
