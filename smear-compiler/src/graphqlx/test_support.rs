//! The model's builder, and analyses of the models it builds, for tests outside this crate.
//!
//! Behind the `test-support` feature, and hidden even then. `pub` is forced only because `smear`'s
//! integration tests are separate crates: they build small models through the builder the analysis
//! writes its own with, and walk them as a consumer walks an analysis. It is not API, and it
//! changes with the builder.

pub use super::model::{Counts, ModelBuilder};

use std::{
  format,
  string::{String, ToString},
  vec::Vec,
};

use tokora::diagnostic::{Code, Location};

use super::{
  UnboundedInstantiation, Visitor,
  analysis::{Analysis, resolve_door},
  id::{ApplicationId, DefId},
  limits::Limits,
  model::Model,
  package::Package,
  resolve::{NonZeroAlias, Resolved},
  rules::{Accepted, Meanings, Rules, accepted, accepts_application},
  source::SourceMap,
  text::SourceText,
};

/// An analysis of the finished `model`: what [`conclude`] answers when no rule runs.
pub fn analysis_of(model: Model, limits: &Limits) -> Analysis {
  Analysis::of_model(model, limits, &mut ())
}

/// The analysis `analyze` concludes from the finished `model` when `rules` run in place of smear's
/// own rule set, under the diagnostic ceiling of `limits`, which [`visit`](super::visit) keeps to
/// as well.
///
/// The marks the builder applied are the phases': the rules read them as they walk every supplied
/// package, and the errors the rules report mark the model once the walk has ended. The analysis's
/// diagnostics are the rules'.
///
/// A model built here has no texts, so each source of the analysis's map has the package the model
/// gives it, its package source first, and every other one is a file with no path and no length.
pub fn conclude<V: Visitor + ?Sized>(model: Model, limits: &Limits, rules: &mut V) -> Analysis {
  Analysis::of_model(model, limits, rules)
}

/// smear's own rules, each by its type's name with the codes it reports: the table the liveness
/// test reads.
pub const RULES: &[(&str, &[Code])] = Rules::TABLE;

/// How many members, type occurrences, values, applications and types `model` holds: the lengths of
/// the five tables whose ids the public model answers no whole range of, for the tests that check a
/// walk reaches every row of each.
pub fn counts(model: &Model) -> Counts {
  model.counts()
}

/// How many bytes `model`'s text arena holds: every spelling it keeps, literals' among them, but
/// names and paths, which have pools of their own. For the tests that pin that what the model
/// keeps of the values written is bounded by the source.
pub fn text_len(model: &Model) -> usize {
  model.text_len()
}

/// How many integer records `model`'s integer table holds.
pub fn int_count(model: &Model) -> usize {
  model.int_count()
}

/// How many bytes `model`'s integer magnitude pool holds.
pub fn magnitudes_len(model: &Model) -> usize {
  model.magnitudes_len()
}

/// What an analysis spent of the budgets coercion charges.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct Spent {
  /// Of `Limits::max_value_steps`.
  pub value_steps: u32,
  /// Of `Limits::max_expression_steps`.
  pub expression_steps: u32,
  /// Of `Limits::max_values`, what lowering read included.
  pub values: u32,
}

/// How many turns the loops of coercion that count, evaluate, decode and search values made: what
/// was done, whatever was paid for it. For the tests that hold it to a multiple of what a program
/// writes. Zero for an analysis no phase ran for.
pub fn work(analysis: &Analysis) -> u64 {
  analysis.work
}

/// What `analysis` spent of the budgets coercion charges. Nothing for an analysis no phase ran for.
pub fn spent(analysis: &Analysis) -> Spent {
  analysis.spent
}

/// The definitions that grow by the graph [`UnboundedInstantiation`] builds in its `begin` over
/// the finished `model`, whose files `sources` holds, in id order: empty when that graph cannot be
/// numbered. For the test that holds the rule and `Def::grows`, which the analysis reads off the
/// same graph once instantiation has typed every occurrence, to one answer: a definition that grows
/// only through a type a value writes is not among these.
pub fn grown_by_the_rule(model: &Model, sources: &SourceMap) -> Vec<DefId> {
  match UnboundedInstantiation::graph(model, sources) {
    Ok(grown) => grown.defs,
    Err(_) => Vec::new(),
  }
}

/// One extension of a definition as the orphan rule's predicate judges it: see
/// [`judged_extensions`].
#[derive(Debug)]
pub struct JudgedExtension {
  /// Where the extension names the definition it extends: where the rule reports refusing it.
  pub location: Location,
  /// Whether `rules::accepted` refuses it whole.
  pub refused: bool,
  /// Where each of its applications names its directive, which is where the rule reports refusing
  /// one, with whether `rules::accepts_application` accepts it.
  pub applications: Vec<(Location, bool)>,
}

/// Each extension of each definition of the finished `model`, whose files `sources` holds, as the
/// orphan rule's predicate judges it, in definition and then contribution order: the statement of
/// the rule the phases read before the model is finished, for the test that holds it and the
/// rule's own reports to one answer.
pub fn judged_extensions(model: &Model, sources: &SourceMap) -> Vec<JudgedExtension> {
  let meanings = Meanings::of(model);
  let mut judged: Vec<JudgedExtension> = Vec::new();
  for def in model.defs() {
    for part in model.def(def).contributions() {
      if !part.is_extension() {
        continue;
      }
      let answer = accepted(model, sources, def, &part);
      let applications = part
        .applications()
        .iter()
        .map(|application: &ApplicationId| {
          (
            model.application(*application).path_location(),
            accepts_application(model, meanings, answer, *application),
          )
        })
        .collect();
      judged.push(JudgedExtension {
        location: part.location(),
        refused: answer == Accepted::Refused,
        applications,
      });
    }
  }
  judged
}

/// What `path` names, written in the module `module` of `root` beside `dependencies`, where
/// `params` are the generic parameters in scope: the one door to the resolver the analysis builds,
/// asked as lowering asks it.
///
/// `module` is spelled as `Model::module_by_path` takes it, `^::package` then the names of the
/// modules down from its root. `path` is spelled as written, `~::`, `^::` and `..::` included; `@`
/// before it asks for a directive, `mod ` before it for a module, and anything else for a type.
///
/// The answer is a definition's canonical name, `^::core::NonZero<^::core::u32>` for a `NonZero`
/// alias, `mod ` and the module's path for a module, `param ` and its name for a generic
/// parameter, or `None` when `module` names no module or `path` resolves to nothing. Why it does
/// not resolve is reported nowhere: the analysis's diagnostics say that.
pub fn resolve<S: SourceText>(
  root: &Package<S>,
  dependencies: &[Package<S>],
  module: &str,
  params: &[&str],
  path: &str,
) -> Option<String> {
  let spelled: Vec<&[u8]> = params.iter().map(|param: &&str| param.as_bytes()).collect();
  let (model, answer) = resolve_door(root, dependencies, module, &spelled, path)?;
  match answer {
    Resolved::Def(def) => Some(model.canonical_name(def).to_string()),
    Resolved::NonZero(NonZeroAlias {
      non_zero,
      primitive,
    }) => Some(format!(
      "{}<{}>",
      model.canonical_name(non_zero),
      model.canonical_name(primitive)
    )),
    Resolved::Module(id) => {
      let module = model.module(id);
      let mut text = format!("mod ^::{}", model.package(module.package()).name());
      for segment in module.path() {
        text.push_str("::");
        text.push_str(model.name(*segment));
      }
      Some(text)
    }
    Resolved::Param(index) => params
      .get(index as usize)
      .map(|param: &&str| format!("param {param}")),
    Resolved::Unresolved => None,
  }
}
