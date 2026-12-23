//! What a run is told before it starts, by whoever starts it.

use std::collections::{BTreeMap, BTreeSet};

use smear_compiler::graphqlx::{Analysis, DefId, MemberId, Model};
use syn::Path;

use crate::{HeldType, Written, externs::rooted};

/// What a run decides before it starts: which definitions get no item, which members an item does
/// not have, what a position that names a definition holds, and whether others name the tree's items.
///
/// Its ids are one analysis's: that of the analysis the plan is made from, and the run is made over
/// that very analysis. A clone of it is another analysis here, and the run panics at an id past the
/// analysis's own.
///
/// ```
/// use smear_codegen::{
///   Base, CodegenOptions, Plan, Run, generate_run,
///   graphqlx::{
///     Layout, Limits, Namespace, Options, Package, SourceFile, Tier, analyze,
///   },
/// };
///
/// let root = Package::new("app", Layout::Flat, Tier::Std).with_files([SourceFile::new(
///   "app.graphqlx",
///   "type Post { id: ID! }\ntype Query { post: Post }",
/// )]);
/// let analysis = analyze(&root, &[], &Limits::new(), &Options::new());
/// let texts = analysis.sources().bind(&root, &[]);
/// let query = analysis.model().lookup(Namespace::Type, "^::app::Query").expect("`Query`");
///
/// let mut plan = Plan::new(&analysis);
/// plan.skip(query);
/// let base = Base::new(CodegenOptions::new());
/// let output = generate_run(Run::new(&base).with_plan(plan), &analysis, &texts).into_output();
/// let file = output.file().expect("a file");
/// assert!(file.contains("pub struct Post") && !file.contains("pub struct Query"));
/// ```
#[derive(Clone, Debug)]
pub struct Plan<'a> {
  model: &'a Model,
  /// Where the tree is, printed, when others name its items.
  root: Option<String>,
  skipped: BTreeSet<DefId>,
  left_out: BTreeSet<MemberId>,
  held: BTreeMap<DefId, HeldType>,
  found: BTreeMap<DefId, Written<'a>>,
}

impl<'a> Plan<'a> {
  /// The plan that writes every definition, and holds each where it is named.
  pub fn new(analysis: &'a Analysis) -> Self {
    Self {
      model: analysis.model(),
      root: None,
      skipped: BTreeSet::new(),
      left_out: BTreeSet::new(),
      held: BTreeMap::new(),
      found: BTreeMap::new(),
    }
  }

  /// This tree's root module is at `root`, so other trees may name its items. The tree itself names
  /// them by relative paths all the same, and no item of it changes.
  ///
  /// # Panics
  ///
  /// As [`ExternPackage::new`](crate::ExternPackage::new) says.
  pub fn at(&mut self, root: Path) -> &mut Self {
    self.root = Some(rooted(&root, "the path of a tree's root module"));
    self
  }

  /// `def` gets no item, and the hook of its kind is not called.
  /// [`Generator::extra_items`](crate::Generator::extra_items) is: the type that
  /// [`HeldType::beside`](crate::HeldType::beside) names is written there. A position of the tree
  /// that names `def` is `smear::codegen::unsupported`, unless the plan holds it as another type.
  ///
  /// An interface that is skipped has no trait, no extension trait and no value enum. An `implements`
  /// entry or a bound that names it, or a marker, is passed over, and an interface that lists it declares
  /// each of its fields itself. An interface that a skipped object implements has no value enum, since the
  /// enum holds every object that the schema says: a position that names it is
  /// `smear::codegen::value-enum-required`.
  pub fn skip(&mut self, def: DefId) -> &mut Self {
    self.found.remove(&def);
    self.skipped.insert(def);
    self
  }

  /// `def`'s item is the one that `run` wrote. The run must have been told where its tree is, with
  /// [`at`](Self::at), and both runs must give the item one shape.
  ///
  /// The last word on where a definition's item is stands, this one or [`skip`](Self::skip), and it
  /// wins over what is stated of the definition's package.
  ///
  /// One shape is one set of members, and one Rust type for each definition that they name. Otherwise
  /// the run is `smear::codegen::model-error`, which says where the two differ. It is one, too, when
  /// this run's options derive a trait for structs or value enums that the item does not derive: what
  /// holds the item could not. A trait that a hook of this run adds to one struct is not looked for,
  /// and rustc reports one that is missing.
  ///
  /// An interface with fields is found with all its kin, in one run: each interface with fields that it
  /// lists, and each interface and object that lists it. Its fields may differ from this run's, and what
  /// they name may not. One with type parameters is not found: each tree that needs it writes it.
  ///
  /// An object that is found has no impl of an interface which this run writes, since an impl here cannot
  /// read its fields. That is a `smear::codegen::left-out` warning at the entry; the interface has no
  /// value enum, and no getter lends such an object as the trait's. Where a bound of this tree asks for
  /// that impl, rustc says so, E0277, and the crate that includes the tree may write it. So it does where
  /// an object and a marker are found in two different trees, neither of which wrote the impl.
  ///
  /// A marker reads nothing, so it and what lists it are found apart: each impl is written here, for the
  /// trait or for the item at its path. A Rust type that no run writes, a scalar's or the one a plan holds
  /// a definition as, has one impl of a found marker, from the first run that needs it.
  pub fn find_in(&mut self, def: DefId, run: &Written<'a>) -> &mut Self {
    self.skipped.remove(&def);
    self.found.insert(def, run.clone());
    self
  }

  /// `member`, a field of an object or an interface, is not in its item. A member that a request
  /// writes, or an enum's value, cannot be left out: the run is then `smear::codegen::model-error`
  /// at it.
  ///
  /// The trait of an interface has no getter for a field that is left out of it, and one that lists that
  /// interface and has the field declares it. A field of an object that such a trait still reads is
  /// `smear::codegen::model-error`: leave it out of the interface too.
  pub fn leave_out(&mut self, member: MemberId) -> &mut Self {
    self.left_out.insert(member);
    self
  }

  /// A position that names `def` holds `ty`, and not `def`'s item. The last word on what a
  /// definition is held as stands.
  ///
  /// The item is written all the same, an interface's trait and an object's impls too, unless
  /// [`skip`](Self::skip) says otherwise. An interface that a held object implements has no value enum,
  /// since no getter of `ty` is known. `ty` has an impl of each marker that the definition lists.
  pub fn hold_as(&mut self, def: DefId, ty: HeldType) -> &mut Self {
    self.held.insert(def, ty);
    self
  }

  /// Whether the plan was made from the analysis that holds `model`. Two models that are alive have
  /// two addresses, and the plan keeps its own alive.
  pub(crate) fn is_of(&self, model: &Model) -> bool {
    core::ptr::eq(self.model, model)
  }

  /// Where the tree's root module is, printed, when the plan says.
  pub(crate) fn root(&self) -> Option<&str> {
    self.root.as_deref()
  }

  /// The run that wrote the item of each definition found elsewhere.
  pub(crate) const fn found(&self) -> &BTreeMap<DefId, Written<'a>> {
    &self.found
  }

  /// The definitions that get no item.
  pub(crate) const fn skipped(&self) -> &BTreeSet<DefId> {
    &self.skipped
  }

  /// What each definition is held as.
  pub(crate) const fn held(&self) -> &BTreeMap<DefId, HeldType> {
    &self.held
  }

  /// The members left out of their items.
  pub(crate) const fn left_out(&self) -> &BTreeSet<MemberId> {
    &self.left_out
  }
}
