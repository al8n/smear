//! Instantiation: the phase after lowering, which gives each definition its built-in meaning,
//! checks each definition's defaults where they are written, gives every type occurrence its
//! type, and judges the bounds of every instantiation the program writes.
//!
//! It reads no document: it reads the rows lowering wrote, through the builder, and writes onto
//! them. It does seven things, in this order: built-in meaning; each definition's defaults; every
//! occurrence's type; every application's count of type arguments; the bounds of every written
//! instantiation, which the `bounds` module holds; every application's complete type arguments;
//! and its directive's bounds at each application, which the `bounds` module holds too.
//!
//! # Built-in meaning
//!
//! `core`'s `@marker`, `@set` and `@map` are found once, each by its name among the directives
//! `core`'s root module declares. An application means one of them when it resolved to that
//! definition, whatever path it is written with; a directive of the program's own means nothing
//! here, whatever its name. A definition's built-in meaning is its own package's to say: an
//! application counts only when the package that wrote it is the package that wrote the
//! definition, which is the package of the module its declaration is written in. So the root
//! package's extension of a built-in gives the built-in no meaning, and the orphan rule refuses
//! the directive, by the same test; a GraphQL built-in the root package replaces is the root
//! package's own, and an extension the root package writes of it counts. Each definition's
//! applications that count, every contribution's, are then looked at once: an interface that
//! applies `@marker` is a marker, and a scalar that applies `@set` or `@map` stands for that
//! collection, the first of the two in application order when it applies both. A definition of
//! another kind gets neither: where a directive may stand is a rule's to judge.
//!
//! # Defaults, where they are written
//!
//! Each definition's type parameters are read once. The least number of type arguments it takes is
//! one past its last parameter with no default, so every parameter from there on has a default and
//! a use leaves out a suffix of them. Defaults are trailing: the first parameter with no default
//! that follows one with a default is `generic-default`, since that default could never fill.
//!
//! A default may name any parameter of its definition, written before it or after it, but no
//! cycle among a definition's own defaults: a use that leaves out the lowest parameter on a cycle
//! leaves out the whole cycle, and could never be filled. The graph has a vertex for each
//! parameter from the least number on, and an edge from one to each such parameter its default's
//! written tree names, anywhere in it; a parameter below the least number is always written, and
//! is no vertex. Its strongly connected components are its groups, and a group holds a cycle when
//! an edge joins two of its members, or one to itself. Each such group is `generic-default` once,
//! at the default of its lowest parameter, which can never fill: a use that leaves that parameter
//! out leaves out the whole group. A default that only leads into a group says nothing, since a
//! use that writes the group's parameters fills it.
//!
//! The check costs one walk of each default's written tree, an edge for each parameter it names,
//! and one run of Tarjan's algorithm over them, all of it written by the definition, and holds its
//! tables only while the definition is checked.
//!
//! # Types
//!
//! Every type occurrence is then given its type, tree by tree in id order: an occurrence no tree
//! has typed yet is the root of the next one, which is a default, a bound's interface, an
//! `implements` entry, a union member, an application's type argument, a member's type or a root.
//! A tree is typed with explicit stacks, each occurrence after its written arguments, or after its
//! element, so a type is interned where the model's walk first needs it, its arguments before it.
//!
//! - A path that names nothing is the one unresolved type, and so is everything that holds one:
//!   name resolution reported it, and nothing more is said.
//! - A list is the list of its element's type.
//! - A type parameter is that parameter of its definition, in a default's own tree too, whatever
//!   its index; written with type arguments, it is `generic-arity`.
//! - An alias such as `NonZeroU32` is `NonZero` of the primitive it spells, told by what lowering
//!   noted of it and never by its spelling; written with type arguments, it is `generic-arity`.
//!   The primitive is its one slot, made what the same type written as an argument would be, so
//!   the alias and the form it spells are one type whatever `NonZero` is.
//! - An occurrence of a definition writes no more type arguments than the definition has type
//!   parameters, and no fewer than it takes, three numbers compared, or it is `generic-arity`.
//!   Its written arguments' types are its first slots, a collection's key or element made non-null
//!   there however it is written, and the slots it leaves out are filled from their defaults. Its
//!   type is the named type of all its slots, in its own nullness, and when it is typed for its own
//!   sake and names no parameter, its type is listed among the definition's instantiations.
//!
//! # Filling what is left out
//!
//! An occurrence that leaves arguments out, an application among them, asks the fill table first:
//! for each definition and the types of the slots its occurrences write, the complete type, or why
//! it could not be built. On a
//! miss it pays a step of substitution for each slot it leaves out, then fills its empty slots in
//! index order. Filling a slot types the written tree of that parameter's default, substituted for
//! the occurrence: every node of the tree costs a step, and a parameter in it reads the
//! occurrence's slot, filling an empty one first, there and then. A fill whose definition, written
//! count and parameter are those of a fill in progress is a cycle, and fails. A substituted node
//! writes no row and reports nothing: it fails at its first failure, and its failure takes with it
//! the occurrence whose slot its tree fills, which records why in the table, at the slot its own
//! order had reached. The occurrence typed for its own sake at the bottom reports: past a limit,
//! `resource-limit`; a cycle, inside a default's own tree, `generic-default`; anything else,
//! `generic-arity`, with a label at the default that cannot fill it.
//!
//! # What bounds it
//!
//! Nothing follows a type into its definition's members, so a definition that names itself with a
//! growing argument costs its written occurrences and no more. What a program's bytes do not pay
//! for is filling, and each fill is paid from `Limits::max_substitutions`: each distinct set of
//! written slots is filled once, every slot and every node its fills walk charged, and the table
//! answers every later occurrence with the same slots in a logarithm, each type's non-null form
//! made once. A type that nests deeper than `Limits::max_generic_depth`, a list counting a level,
//! and an instantiation of a generic definition past `Limits::max_instantiations`, both nullnesses
//! counting once, are refused; an occurrence that cannot be built for a limit is `resource-limit`
//! where it is written, and an application at its path. The built-in library is typed whatever the
//! limits, and fills nothing.
//!
//! # Applications
//!
//! An application whose directive resolved writes no more type arguments than the directive has
//! type parameters, and no fewer than it takes, or it is `generic-arity`, at its path. Its type
//! arguments are occurrences the walk types.
//!
//! Once every written instantiation's bounds are judged, each application whose count its
//! directive takes, of a directive with a type parameter, has its complete type arguments, in id
//! order: it is typed as an occurrence of its directive would be, with no `!`, its written type
//! arguments' types its first slots and the slots it leaves out filled from their defaults, a
//! default that names a parameter written after it filled first. Its type is the directive's named
//! type with every slot, one level deeper than its deepest type argument, depth-checked and counted
//! as an instantiation is; its complete type arguments are that type's arguments, and it is no
//! instantiation the program writes. It reports at its path, naming the directive with its `@`: a
//! default that cannot fill a slot, `generic-arity`, with a label at the default; past a limit,
//! `resource-limit`. Its type is then the unresolved type, as it is when a written type argument is
//! unresolved. Completing them last leaves every occurrence's type and every verdict on an
//! occurrence's bounds as they would be with no application.
//!
//! # Bounds
//!
//! Every written occurrence of a definition that has a bound is judged by its complete type,
//! a slot a default filled included: each bound in turn, its interface type with the type's
//! arguments in place of the definition's type parameters, which the argument for the bounded
//! parameter, without its own `!`, must satisfy. The first that fails is `unsatisfied-bound`, at
//! the occurrence, which keeps its type. A type's verdict is made once and shared by its two
//! nullnesses, a pair of an argument and an interface type is asked once, and every step beyond
//! one lookup per occurrence is paid from `Limits::max_bound_steps`; an occurrence whose bounds a
//! limit kept from being judged is `resource-limit`. Last, each application of a directive that has
//! a bound is judged so by its type, once its type arguments are complete, on the same budget,
//! and reported at its path. The `bounds` module says what is judged, and what is not.

use std::{
  borrow::Cow,
  boxed::Box,
  collections::{BTreeMap, BTreeSet},
  format,
  string::String,
  vec,
  vec::Vec,
};

use crate::kernel::scc;
use tokora::diagnostic::Location;

use super::{
  builtin::{ALLOC, CORE, DIRECTIVE, TYPE},
  code::DiagnosticKind,
  declare::{Binding, Declarations},
  diagnostic::{Diagnostic, Excerpt, Message, Reporter},
  id::{ApplicationId, DefId, PackageId, PoolRange, TyId, TypeExprId, dense},
  model::{
    Applied, Collection, DefKind, Keys, ModelBuilder, Resolution, Shape, TypeParamRef, Written,
    WrittenParam,
  },
  set::ROOT,
  source::SourceMap,
  types::{Limit, Spent, Types},
};

mod bounds;

/// Instantiates what lowering left in `builder`, whose declarations are `declarations` and whose
/// sources `sources` numbers, with the type services and budgets of `types`, reporting into
/// `reporter`: each definition's built-in meaning, then its defaults, checked where they are
/// written, then every occurrence's type, then every application's count of type arguments, then
/// the bounds of every written instantiation, then every application's complete type arguments,
/// then its directive's bounds at each application.
pub(crate) fn instantiate(
  declarations: &Declarations<'_, '_>,
  sources: &SourceMap,
  types: &mut Types,
  builder: &mut ModelBuilder,
  reporter: &mut Reporter,
  keep_typing: bool,
) {
  meaning(declarations, sources, builder);
  let Defaults { least, roots } = defaults(builder, reporter);
  let Aliases {
    has_aliases,
    cyclic,
  } = alias_cycles(builder, reporter);
  // The built-in definitions satisfaction is keyed on, each by its name in its package's root
  // module, never by a spelling a program writes.
  let keys = Keys {
    map_key: binding(declarations, builder, CORE, TYPE, b"MapKey"),
    non_zero: binding(declarations, builder, CORE, TYPE, b"NonZero"),
    string: binding(declarations, builder, ALLOC, TYPE, b"string"),
    id: binding(declarations, builder, ALLOC, TYPE, b"id"),
  };
  let mut typing = Typing {
    builder,
    reporter,
    types,
    least,
    roots,
    has_aliases,
    cyclic,
    supplied: sources.package_sources(ROOT).start(),
    table: BTreeMap::new(),
    alias_slots: Vec::new(),
    alias_slot_cache: BTreeMap::new(),
    alias_occurrence_slots: BTreeMap::new(),
    progress: BTreeSet::new(),
    frames: Vec::new(),
    values: Vec::new(),
    key: Vec::new(),
    library: false,
    in_default: false,
  };
  typing.trees();
  if typing.has_aliases {
    typing.check_alias_bounds();
  }
  typing.applications();
  let mut judging = bounds::Judging::new(keys);
  typing.bounds(&mut judging);
  typing.complete_applications();
  typing.application_bounds(&mut judging);
  if typing.has_aliases || keep_typing {
    typing.types.bare_aliases = Some(BareAliases {
      least: typing.least,
      has_aliases: typing.has_aliases,
      cyclic: typing.cyclic,
      table: typing.table,
      alias_slots: typing.alias_slots,
      alias_slot_cache: typing.alias_slot_cache,
      judging,
    });
  }
}

/// Reusable instantiation and bound-checking caches transferred from instantiation to coercion
/// when the program uses type aliases, typed forms, field/type defaults, or generic defaults, so
/// on-demand typing shares the same fill table, pooled slots, bound verdicts and resource budgets
/// without double charging.
pub(crate) struct BareAliases {
  least: Vec<u32>,
  has_aliases: bool,
  cyclic: BTreeSet<DefId>,
  table: BTreeMap<Box<[u32]>, Result<TyId, Failure>>,
  alias_slots: Vec<TyId>,
  alias_slot_cache: BTreeMap<Box<[u32]>, PoolRange>,
  judging: bounds::Judging,
}

impl BareAliases {
  /// The built-in definitions satisfaction (`Model::judge`) is keyed on.
  pub(crate) const fn keys(&self) -> Keys {
    self.judging.keys
  }
}

/// Expands a type alias `alias` used with zero written arguments at `at` (as the prefix of a
/// qualified enum value) through the normal default-filling, cycle-checking, bound-checking and
/// resource-accounting machinery. Returns `None` when expansion failed or produced the unresolved
/// type (after reporting any new error at `at`).
pub(crate) fn expand_bare_alias(
  bare: &mut BareAliases,
  sources: &SourceMap,
  types: &mut Types,
  builder: &mut ModelBuilder,
  reporter: &mut Reporter,
  alias: DefId,
  at: Location,
) -> Option<TyId> {
  instantiate_bare_def(bare, sources, types, builder, reporter, alias, at)
}

/// Instantiates a definition `def` (a type alias or a named definition) written with zero type
/// arguments at `at`, filling omitted defaulted parameters, checking bounds, and reporting any
/// arity, default, bound, or resource error at `at`.
pub(crate) fn instantiate_bare_def(
  bare: &mut BareAliases,
  sources: &SourceMap,
  types: &mut Types,
  builder: &mut ModelBuilder,
  reporter: &mut Reporter,
  def: DefId,
  at: Location,
) -> Option<TyId> {
  let is_alias = builder.def_kind(def) == Some(DefKind::Alias);
  if !is_alias && builder.type_param_count(def) == 0 {
    return Some(builder.intern_named(def, &[], false));
  }
  let supplied = sources.package_sources(ROOT).start();
  let mut typing = Typing {
    builder,
    reporter,
    types,
    least: core::mem::take(&mut bare.least),
    roots: Vec::new(),
    has_aliases: bare.has_aliases,
    cyclic: core::mem::take(&mut bare.cyclic),
    supplied,
    table: core::mem::take(&mut bare.table),
    alias_slots: core::mem::take(&mut bare.alias_slots),
    alias_slot_cache: core::mem::take(&mut bare.alias_slot_cache),
    alias_occurrence_slots: BTreeMap::new(),
    progress: BTreeSet::new(),
    frames: Vec::new(),
    values: Vec::new(),
    key: Vec::new(),
    library: at.source() < supplied,
    in_default: false,
  };
  let of = if is_alias {
    Of::BareAlias(def, at)
  } else {
    Of::BareNamed(def, at)
  };
  typing.push(of, None);
  typing.walk();
  let expanded = typing.values.pop().flatten();
  let unresolved = typing.types.derived.interned_unresolved();
  let resolved = expanded.filter(|ty: &TyId| Some(*ty) != unresolved);
  if let Some(ty) = resolved {
    if is_alias {
      if !typing.builder.def_bounds(def).is_empty() {
        let key = [def.get()];
        if let Some(&range) = typing.alias_slot_cache.get(key.as_slice()) {
          typing.judge_alias_range(&mut bare.judging, None, def, range, at);
        }
      }
    } else {
      typing.judge_bare_named(&mut bare.judging, ty, def, at);
    }
  }
  bare.least = typing.least;
  bare.cyclic = typing.cyclic;
  bare.table = typing.table;
  bare.alias_slots = typing.alias_slots;
  bare.alias_slot_cache = typing.alias_slot_cache;
  resolved
}

/// Types and judges bounds for the freshly materialized `TypeExprId` range `start..end` (belonging
/// to one `Value::typed()` occurrence), returning the root occurrence's resolved `TyId` (or `None`
/// when unresolved).
pub(crate) fn type_and_judge_range(
  bare: &mut BareAliases,
  sources: &SourceMap,
  types: &mut Types,
  builder: &mut ModelBuilder,
  reporter: &mut Reporter,
  start: u32,
  end: u32,
) -> Option<TyId> {
  let supplied = sources.package_sources(ROOT).start();
  let mut typing = Typing {
    builder,
    reporter,
    types,
    least: core::mem::take(&mut bare.least),
    roots: Vec::new(),
    has_aliases: bare.has_aliases,
    cyclic: core::mem::take(&mut bare.cyclic),
    supplied,
    table: core::mem::take(&mut bare.table),
    alias_slots: core::mem::take(&mut bare.alias_slots),
    alias_slot_cache: core::mem::take(&mut bare.alias_slot_cache),
    alias_occurrence_slots: BTreeMap::new(),
    progress: BTreeSet::new(),
    frames: Vec::new(),
    values: Vec::new(),
    key: Vec::new(),
    library: false,
    in_default: false,
  };
  for index in start..end {
    let id = TypeExprId::new(index);
    let Some(occurrence) = typing.builder.occurrence(id) else {
      continue;
    };
    if occurrence.ty.is_some() {
      continue;
    }
    typing.library = occurrence.location.source() < typing.supplied;
    typing.in_default = false;
    typing.tree(id);
  }
  for index in start..end {
    typing.judge_occurrence(&mut bare.judging, TypeExprId::new(index));
  }
  let unresolved = typing.types.derived.interned_unresolved();
  let root_ty = typing
    .builder
    .occurrence(TypeExprId::new(start))
    .and_then(|occ| occ.ty)
    .filter(|ty: &TyId| Some(*ty) != unresolved);
  bare.least = typing.least;
  bare.cyclic = typing.cyclic;
  bare.table = typing.table;
  bare.alias_slots = typing.alias_slots;
  bare.alias_slot_cache = typing.alias_slot_cache;
  root_ty
}

/// Silently resolves `def` (named definition or type alias) with written `args` and `non_null`,
/// filling omitted defaults and expanding aliases without reporting diagnostics or recording
/// written instantiations. Returns `None` if resolution fails or produces the unresolved type.
pub(crate) fn resolve_def_silent(
  bare: &mut BareAliases,
  sources: &SourceMap,
  types: &mut Types,
  builder: &mut ModelBuilder,
  def: DefId,
  args: &[TyId],
  non_null: bool,
) -> Option<TyId> {
  let is_alias = builder.def_kind(def) == Some(DefKind::Alias);
  if !is_alias && args.is_empty() && builder.type_param_count(def) == 0 {
    if non_null {
      let _ = builder.intern_named(def, &[], false);
    }
    return Some(builder.intern_named(def, &[], non_null));
  }
  let supplied = sources.package_sources(ROOT).start();
  let mut silent_reporter = Reporter::without_marks(0);
  let mut typing = Typing {
    builder,
    reporter: &mut silent_reporter,
    types,
    least: core::mem::take(&mut bare.least),
    roots: Vec::new(),
    has_aliases: bare.has_aliases,
    cyclic: core::mem::take(&mut bare.cyclic),
    supplied,
    table: core::mem::take(&mut bare.table),
    alias_slots: core::mem::take(&mut bare.alias_slots),
    alias_slot_cache: core::mem::take(&mut bare.alias_slot_cache),
    alias_occurrence_slots: BTreeMap::new(),
    progress: BTreeSet::new(),
    frames: Vec::new(),
    values: Vec::new(),
    key: Vec::new(),
    library: false,
    in_default: false,
  };
  typing.push(
    Of::Silent(SilentType {
      def,
      alias: is_alias,
      written: dense(args.len()),
      non_null,
    }),
    None,
  );
  for &arg in args {
    typing.values.push(Some(arg));
  }
  typing.walk();
  let resolved = typing.values.pop().flatten();
  let unresolved = typing.types.derived.interned_unresolved();
  let result = resolved.filter(|ty: &TyId| Some(*ty) != unresolved);
  bare.least = typing.least;
  bare.cyclic = typing.cyclic;
  bare.table = typing.table;
  bare.alias_slots = typing.alias_slots;
  bare.alias_slot_cache = typing.alias_slot_cache;
  result
}

/// Gives each definition its built-in meaning: an interface its own package applies `core`'s
/// `@marker` to is a marker, and a scalar its own package applies `core`'s `@set` or `@map` to
/// stands for that collection. `sources` tells which package wrote each application.
fn meaning(declarations: &Declarations<'_, '_>, sources: &SourceMap, builder: &mut ModelBuilder) {
  let marker = binding(declarations, builder, CORE, DIRECTIVE, b"marker");
  let set = binding(declarations, builder, CORE, DIRECTIVE, b"set");
  let map = binding(declarations, builder, CORE, DIRECTIVE, b"map");
  for index in 0..builder.def_count() {
    let def = DefId::new(index);
    match builder.def_kind(def) {
      Some(DefKind::Interface) => {
        if let Some(wanted) = marker
          && let Some(own) = own_package(declarations, def)
          && applies(builder, sources, own, def, wanted)
        {
          builder.set_marker(def);
        }
      }
      Some(DefKind::Scalar) => {
        let Some(own) = own_package(declarations, def) else {
          continue;
        };
        let collection =
          builder
            .def_applications(def)
            .iter()
            .find_map(|application: &ApplicationId| {
              stands_for(builder, sources, own, *application, set, map)
            });
        if let Some(collection) = collection {
          builder.set_collection(def, collection);
        }
      }
      _ => {}
    }
  }
}

/// The package that wrote `def`: the package of the module its declaration is written in. That is
/// the root package for a GraphQL built-in it replaces, whose definition it writes though the
/// definition stays the built-in's, and `core` for a primitive `core` materialises. It is the
/// package `SourceMap::written_by` answers of the definition's own contribution, which lowering
/// appends where the declaration is written, and which the orphan rule reads. Coercion tells an
/// input object OneOf with it too.
pub(crate) fn own_package(declarations: &Declarations<'_, '_>, def: DefId) -> Option<PackageId> {
  let declaration = declarations.defs.get(def.get() as usize)?;
  let module = declarations
    .modules
    .get(declaration.module.get() as usize)?;
  Some(PackageId::new(dense(module.package)))
}

/// The directive `application` resolved to, when the package that wrote it is `own`, the package
/// that wrote the definition it is applied to: an application another package writes gives that
/// definition no meaning, whether or not a rule refuses it. Binding asks it which `@extern`s a
/// scalar's own package writes.
pub(crate) fn own_directive(
  builder: &ModelBuilder,
  sources: &SourceMap,
  own: PackageId,
  application: ApplicationId,
) -> Option<DefId> {
  let Applied {
    directive: Resolution::Resolved(directive),
    at,
    ..
  } = builder.applied(application)?
  else {
    return None;
  };
  (sources.written_by(at) == Some(own)).then_some(directive)
}

/// The collection `application` makes the scalar that applies it stand for, when its own package
/// `own` wrote it: a set when it applies `set`, `core`'s `@set`, and a map when it applies `map`,
/// `core`'s `@map`.
fn stands_for(
  builder: &ModelBuilder,
  sources: &SourceMap,
  own: PackageId,
  application: ApplicationId,
  set: Option<DefId>,
  map: Option<DefId>,
) -> Option<Collection> {
  let directive = own_directive(builder, sources, own, application)?;
  if Some(directive) == set {
    Some(Collection::Set)
  } else if Some(directive) == map {
    Some(Collection::Map)
  } else {
    None
  }
}

/// Whether an application of `def` that its own package `own` wrote, in any of its contributions,
/// applies `directive`. Coercion asks it whether an input object applies `core`'s `@oneOf`.
pub(crate) fn applies(
  builder: &ModelBuilder,
  sources: &SourceMap,
  own: PackageId,
  def: DefId,
  directive: DefId,
) -> bool {
  builder
    .def_applications(def)
    .iter()
    .any(|application: &ApplicationId| {
      own_directive(builder, sources, own, *application) == Some(directive)
    })
}

/// The definition named `name` in the namespace of rank `namespace` that the root module of the
/// built-in package at `package` declares, read off its binding there: `core`'s `@marker` or its
/// `MapKey`, `alloc`'s `string`. `None` when no name so spelled was ever interned, which an
/// analysis's library rules out. Coercion finds the built-ins it keys on with it too.
pub(crate) fn binding(
  declarations: &Declarations<'_, '_>,
  builder: &ModelBuilder,
  package: usize,
  namespace: u8,
  name: &[u8],
) -> Option<DefId> {
  let module = *declarations.roots.get(package)?;
  let sym = builder.find(name)?;
  let key = (module, namespace, sym);
  let at = declarations
    .names
    .binary_search_by(|binding: &Binding| {
      (binding.module, binding.namespace, binding.name).cmp(&key)
    })
    .ok()?;
  declarations
    .names
    .get(at)
    .map(|binding: &Binding| binding.def)
}

/// What a group's report tells its author to do. It does not promise that the definition is legal
/// then: a group can hold a cycle that avoids its lowest parameter, which the next analysis
/// reports.
const GROUP_HELP: &str =
  "give this type parameter no default, and none to the type parameters written before it";

/// An edge of a definition's graph of defaults: the default of `from` names `to` at `at`, both
/// parameters counted from the least number of type arguments the definition takes.
#[derive(Clone, Copy)]
struct Edge {
  from: u32,
  to: u32,
  at: Location,
}

/// What the check of one definition's defaults uses, kept from one definition to the next so that
/// it is allocated once.
#[derive(Default)]
struct Scratch {
  /// The definition's type parameters, in order.
  params: Vec<WrittenParam>,
  /// The edges of its graph: by the parameter whose default holds each, then in pre-order of that
  /// default's tree.
  edges: Vec<Edge>,
  /// The occurrences of the default being walked that are still to visit.
  stack: Vec<TypeExprId>,
  /// For each group, at its lowest member, whether an edge joins two of its members, or one to
  /// itself.
  cyclic: Vec<bool>,
  /// For each group, at its lowest member, where that member is first named in the default of the
  /// lowest other member that names it.
  label: Vec<Option<Location>>,
}

/// What the check of the definitions' defaults hands the types.
struct Defaults {
  /// Each definition's least number of type arguments, by `DefId`, which a count compares with.
  least: Vec<u32>,
  /// The root of every default's tree, ascending, which tells the walk that a tree is a default.
  roots: Vec<TypeExprId>,
}

/// Checks every definition's defaults where they are written, reporting into `reporter`.
fn defaults(builder: &ModelBuilder, reporter: &mut Reporter) -> Defaults {
  let mut scratch = Scratch::default();
  let count = builder.def_count();
  let mut found = Defaults {
    least: Vec::with_capacity(count as usize),
    roots: Vec::new(),
  };
  for index in 0..count {
    let least = definition(builder, reporter, DefId::new(index), &mut scratch);
    found.least.push(least);
    // Defaults are appended in definition order, then parameter order, so their roots ascend.
    found.roots.extend(
      scratch
        .params
        .iter()
        .filter_map(|param: &WrittenParam| param.default),
    );
  }
  found
}

/// Checks the defaults of `def`: that they are trailing, and that no group of them needs each
/// other. Answers the least number of type arguments `def` takes.
fn definition(
  builder: &ModelBuilder,
  reporter: &mut Reporter,
  def: DefId,
  scratch: &mut Scratch,
) -> u32 {
  scratch.params.clear();
  for index in 0..builder.type_param_count(def) {
    if let Some(param) = builder.type_param(def, index) {
      scratch.params.push(param);
    }
  }
  let count = dense(scratch.params.len());
  // One past the last parameter with no default: every parameter from it on has one.
  let least = scratch
    .params
    .iter()
    .rposition(|param: &WrittenParam| param.default.is_none())
    .map_or(0, |at: usize| dense(at).saturating_add(1));
  trailing(builder, reporter, &scratch.params);
  if least < count {
    groups(builder, reporter, def, least, count, scratch);
  }
  least
}

/// Reports the first of `params` with no default that follows one with a default: type arguments
/// bind by position, so the default before it could never fill.
fn trailing(builder: &ModelBuilder, reporter: &mut Reporter, params: &[WrittenParam]) {
  let mut defaulted = false;
  let mut before: Option<TypeExprId> = None;
  for &WrittenParam { name, at, default } in params {
    match default {
      Some(root) => {
        defaulted = true;
        before = Some(root);
      }
      None if defaulted => {
        let kind = DiagnosticKind::GenericDefault;
        let mut report = Diagnostic::builder(kind.code(), at)
          .severity(kind.severity())
          .message(format!(
            "the type parameter `{}` has no default, and follows one that has: type arguments \
             bind by position, so that default could never fill",
            Excerpt(builder.spelling(name))
          ))
          .primary_label(kind.title())
          .help("give this type parameter a default, or remove the defaults written before it");
        // The parameter before it has a default: it is the first with none to follow one.
        if let Some(root) = before
          && let Some(written) = builder.occurrence(root)
        {
          report = report.label(written.location, "the default before it");
        }
        reporter.report(report.build());
        return;
      }
      None => before = None,
    }
  }
}

/// Reports each group of `def`'s defaults that need each other, once, at the default of its lowest
/// parameter. The graph's vertices are the parameters `least..count`, numbered from `least`.
fn groups(
  builder: &ModelBuilder,
  reporter: &mut Reporter,
  def: DefId,
  least: u32,
  count: u32,
  scratch: &mut Scratch,
) {
  // The edges, default by default, each default's tree walked once, in pre-order.
  scratch.edges.clear();
  for (from, param) in (0u32..).zip(scratch.params.iter().skip(least as usize)) {
    let Some(root) = param.default else {
      continue;
    };
    scratch.stack.clear();
    scratch.stack.push(root);
    while let Some(id) = scratch.stack.pop() {
      let Some(occurrence) = builder.occurrence(id) else {
        continue;
      };
      match occurrence.written {
        Written::Param(TypeParamRef { def: owner, index })
          if owner == def && index >= least && index < count =>
        {
          scratch.edges.push(Edge {
            from,
            to: index - least,
            at: occurrence.location,
          });
        }
        Written::List(element) => scratch.stack.push(element),
        _ => {}
      }
      // Popped first to last, so the tree is walked in pre-order.
      scratch.stack.extend(occurrence.args.iter().rev().copied());
    }
  }

  let vertices = count.saturating_sub(least) as usize;
  let edges: &[Edge] = &scratch.edges;
  let group = scc::components(vertices, |node: usize, successors: &mut Vec<u32>| {
    let first = edges.partition_point(|edge: &Edge| (edge.from as usize) < node);
    let row: &[Edge] = edges.get(first..).unwrap_or_default();
    successors.extend(
      row
        .iter()
        .take_while(|edge: &&Edge| edge.from as usize == node)
        .map(|edge: &Edge| edge.to),
    );
  });

  // One pass over the edges: which groups hold a cycle, and where each group's lowest member is
  // first named by another member, the lowest such member's default first, each in pre-order.
  scratch.cyclic.clear();
  scratch.cyclic.resize(vertices, false);
  scratch.label.clear();
  scratch.label.resize(vertices, None);
  for edge in edges {
    let (Some(&source), Some(&target)) =
      (group.get(edge.from as usize), group.get(edge.to as usize))
    else {
      continue;
    };
    if source != target {
      continue;
    }
    if let Some(cyclic) = scratch.cyclic.get_mut(target as usize) {
      *cyclic = true;
    }
    if edge.to == target
      && edge.from != edge.to
      && let Some(label) = scratch.label.get_mut(target as usize)
      && label.is_none()
    {
      *label = Some(edge.at);
    }
  }

  // One report a group that holds a cycle, in the order of its lowest parameter.
  let kind = DiagnosticKind::GenericDefault;
  for (node, &name) in group.iter().enumerate() {
    if name != dense(node) || !scratch.cyclic.get(node).copied().unwrap_or(false) {
      continue;
    }
    let Some(&WrittenParam {
      name: sym,
      default: Some(root),
      ..
    }) = scratch.params.get(node + least as usize)
    else {
      continue;
    };
    let Some(default) = builder.occurrence(root) else {
      continue;
    };
    let spelled = Excerpt(builder.spelling(sym));
    // A group of more than one has an edge into its lowest member from another; one of a single
    // parameter is a default that names its own parameter.
    let label = scratch.label.get(node).copied().flatten();
    let message = match label {
      Some(_) => format!(
        "the default of `{spelled}` can never fill: a use that leaves `{spelled}` out leaves out \
         the whole group of type parameters whose defaults need each other"
      ),
      None => format!("the default of `{spelled}` names `{spelled}` itself, so it can never fill"),
    };
    let mut report = Diagnostic::builder(kind.code(), default.location)
      .severity(kind.severity())
      .message(message)
      .primary_label(kind.title())
      .help(GROUP_HELP);
    if let Some(at) = label {
      report = report.label(at, "named here, by a default of the same group");
    }
    reporter.report(report.build());
  }
}

/// What a count of type arguments tells its author, of a definition that has a type parameter.
const COUNT_HELP: &str =
  "write a type argument for each type parameter, leaving out only trailing defaulted ones";

/// What the alias cycle check finds: whether the model holds any type alias, and the aliases that
/// lie on a cycle of aliased types.
struct Aliases {
  /// Whether the model holds at least one `DefKind::Alias`.
  has_aliases: bool,
  /// Every type alias belonging to a cyclic strongly connected component: each has no expansion.
  cyclic: BTreeSet<DefId>,
}

/// Finds every group of type aliases whose aliased types name one another, directly or through
/// other aliases, at any depth, and reports `alias-cycle` once for each group at the name of its
/// least member. Does no work when the model holds no type alias.
fn alias_cycles(builder: &ModelBuilder, reporter: &mut Reporter) -> Aliases {
  if !builder.has_aliases() {
    return Aliases {
      has_aliases: false,
      cyclic: BTreeSet::new(),
    };
  }
  let mut aliases: Vec<DefId> = Vec::new();
  for index in 0..builder.def_count() {
    let def = DefId::new(index);
    if builder.def_kind(def) == Some(DefKind::Alias) {
      aliases.push(def);
    }
  }
  if aliases.is_empty() {
    return Aliases {
      has_aliases: false,
      cyclic: BTreeSet::new(),
    };
  }
  // Directed edges between aliases: `from -> to` whenever `from`'s aliased type names `to`
  // anywhere in its written tree (at any depth, including inside lists and type arguments).
  let mut edges: Vec<Edge> = Vec::new();
  let mut stack: Vec<TypeExprId> = Vec::new();
  for (from, &def) in aliases.iter().enumerate() {
    let from = dense(from);
    let Some(root) = builder.def_aliased(def) else {
      continue;
    };
    stack.clear();
    stack.push(root);
    while let Some(id) = stack.pop() {
      let Some(occurrence) = builder.occurrence(id) else {
        continue;
      };
      match occurrence.written {
        Written::Alias(target) => {
          if let Ok(to) = aliases.binary_search(&target) {
            edges.push(Edge {
              from,
              to: dense(to),
              at: occurrence.location,
            });
          }
        }
        Written::List(element) => stack.push(element),
        Written::Named(_) | Written::Param(_) | Written::Unresolved => {}
      }
      stack.extend(occurrence.args.iter().rev().copied());
    }
  }
  let vertices = aliases.len();
  let group = scc::components(vertices, |node: usize, successors: &mut Vec<u32>| {
    let first = edges.partition_point(|edge: &Edge| (edge.from as usize) < node);
    let row: &[Edge] = edges.get(first..).unwrap_or_default();
    successors.extend(
      row
        .iter()
        .take_while(|edge: &&Edge| edge.from as usize == node)
        .map(|edge: &Edge| edge.to),
    );
  });
  let mut cyclic_group: Vec<bool> = vec![false; vertices];
  let mut label: Vec<Option<(Location, bool)>> = vec![None; vertices];
  for edge in &edges {
    let (Some(&source), Some(&target)) =
      (group.get(edge.from as usize), group.get(edge.to as usize))
    else {
      continue;
    };
    if source != target {
      continue;
    }
    if let Some(flag) = cyclic_group.get_mut(target as usize) {
      *flag = true;
    }
    if edge.to == target
      && let Some(slot) = label.get_mut(target as usize)
    {
      let self_ref = edge.from == edge.to;
      // Prefer a label from another member in a mutual cycle, falling back to a self-reference.
      if slot.is_none() || (slot.is_some_and(|(_, was_self)| was_self) && !self_ref) {
        *slot = Some((edge.at, self_ref));
      }
    }
  }
  let mut cyclic: BTreeSet<DefId> = BTreeSet::new();
  for (node, &leader) in group.iter().enumerate() {
    if cyclic_group.get(leader as usize).copied().unwrap_or(false)
      && let Some(&def) = aliases.get(node)
    {
      cyclic.insert(def);
    }
  }
  let kind = DiagnosticKind::AliasCycle;
  for (node, &leader) in group.iter().enumerate() {
    if leader != dense(node) || !cyclic_group.get(node).copied().unwrap_or(false) {
      continue;
    }
    let Some(&def) = aliases.get(node) else {
      continue;
    };
    let at = builder.def_location(def);
    let name = Excerpt(builder.def_name(def));
    let info = label.get(node).copied().flatten();
    let mutual = info.is_some_and(|(_, self_ref)| !self_ref);
    let message = if mutual {
      format!("type alias `{name}` is part of a cycle of type aliases and has no expansion")
    } else {
      format!("type alias `{name}` names itself in its aliased type and has no expansion")
    };
    let mut report = Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(message)
      .primary_label(kind.title())
      .help("break the cycle so each type alias expands to a finite type");
    if let Some((pointed, self_ref)) = info
      && !pointed.is_entire()
    {
      let text = if self_ref {
        "names itself here"
      } else {
        "named here, closing the cycle"
      };
      report = report.label(pointed, text);
    }
    reporter.report(report.build());
  }
  Aliases {
    has_aliases: true,
    cyclic,
  }
}

/// What a type parameter written with type arguments is told.
const PARAM_ARGUMENTS: &str = "a type parameter takes no type argument";

/// What an alias written with type arguments is told.
const ALIAS_ARGUMENTS: &str =
  "an alias such as `NonZeroU32` names one `NonZero`, and takes no type argument";

/// Why a type could not be built, carried unchanged from where it arose to the occurrence typed
/// for its own sake that reports it.
#[derive(Clone, Copy)]
enum Reason {
  /// Filling a slot led back to a fill in progress.
  Cycle,
  /// What a default writes cannot be built as it is written: a path that names nothing, a count of
  /// type arguments, type arguments on a type parameter or an alias.
  Unusable,
  /// A limit.
  Limit(Limit),
}

/// Why an occurrence that leaves arguments out, or expands a type alias, could not be built:
/// the reason, and the slot its order had reached when filling a default (`None` when expanding an
/// alias's aliased type).
#[derive(Clone, Copy)]
struct Failure {
  reason: Reason,
  param: Option<u32>,
}

/// One step of the walk that types a tree.
#[derive(Clone, Copy)]
enum Frame {
  /// An occurrence being typed.
  Visit(Visit),
  /// A slot being filled from its parameter's default, whose tree is typed above it.
  Fill(Fill),
}

/// What a frame of the walk types.
#[derive(Clone, Copy)]
enum Of {
  /// A type occurrence.
  Occurrence(TypeExprId),
  /// A directive application, typed as an occurrence of its directive would be: its written type
  /// arguments, typed before it, are its first slots.
  Application(ApplicationId),
  /// A zero-written-argument type alias occurrence expanded on demand at `Location`.
  BareAlias(DefId, Location),
  /// A zero-written-argument named definition instantiated on demand at `Location`.
  BareNamed(DefId, Location),
  /// A silent on-demand type instantiation or alias expansion with pre-pushed argument types.
  Silent(SilentType),
}

/// Payload for [`Of::Silent`].
#[derive(Clone, Copy)]
struct SilentType {
  def: DefId,
  alias: bool,
  written: u32,
  non_null: bool,
}

/// An occurrence being typed, or an application.
#[derive(Clone, Copy)]
struct Visit {
  /// What it types.
  of: Of,
  /// Where its results start on the value stack: one for each written child typed, an
  /// application's written type arguments, and, once an occurrence of a definition misses the
  /// fill table, one slot for each type parameter.
  start: u32,
  /// Its next written child to type.
  next: u32,
  /// `None` when it is typed for its own sake; otherwise it is a node of a default substituted for
  /// the occurrence at this position on the frame stack, whose slots its parameters read.
  owner: Option<u32>,
  /// What it is doing.
  step: Step,
}

/// What an occurrence being typed is doing.
#[derive(Clone, Copy)]
enum Step {
  /// Typing its written children.
  Children,
  /// An occurrence of a definition that missed the fill table, filling its empty slots in index
  /// order: the slot its order has reached.
  Filling(u32),
  /// A type parameter whose slot was empty, waiting for that slot's fill to end.
  Waiting(u32),
  /// A type alias occurrence whose slots are all ready, waiting for its aliased type's
  /// substituted expansion to finish.
  Expanding,
}

/// A slot being filled.
#[derive(Clone, Copy)]
struct Fill {
  /// The position on the frame stack of the occurrence whose slot it fills.
  frame: u32,
  /// The slot.
  slot: u32,
  /// Its key in the set of fills in progress.
  key: FillKey,
}

/// A fill in progress, as the set of them keys it: the occurrence's definition, how many arguments
/// the occurrence writes, and the slot.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct FillKey {
  /// The occurrence's definition.
  def: DefId,
  /// How many arguments the occurrence writes.
  written: u32,
  /// The slot.
  slot: u32,
}

/// What typing reads of one occurrence's row, or of an application's.
#[derive(Clone, Copy)]
struct Seen {
  /// What it names: an application, its directive.
  written: Written,
  /// How many arguments it writes.
  args: u32,
  /// Whether it is written non-null: an application is not.
  non_null: bool,
  /// Where it is written: an application, where its directive's path is.
  location: Location,
  /// Whether it is an application, whose reports name its directive with its `@`.
  application: bool,
}

/// The walk that types every occurrence, and what it keeps from one tree to the next.
struct Typing<'p> {
  builder: &'p mut ModelBuilder,
  reporter: &'p mut Reporter,
  /// The type services, and the budgets of substitution and of judging bounds.
  types: &'p mut Types,
  /// Each definition's least number of type arguments, by `DefId`.
  least: Vec<u32>,
  /// The root of every default's tree, ascending.
  roots: Vec<TypeExprId>,
  /// Whether the model holds any type alias.
  has_aliases: bool,
  /// Every type alias belonging to a cyclic group, which has no expansion.
  cyclic: BTreeSet<DefId>,
  /// The first source of a supplied package: every source below it is the built-in library's.
  supplied: u32,
  /// The fill and alias-expansion table: by a definition and the types of the slots an occurrence
  /// of it writes, the complete nullable type (or an alias's expanded type before the
  /// occurrence's own `!`), or why it could not be built. Every occurrence that misses it records
  /// what it came to, so each key is filled or expanded once.
  table: BTreeMap<Box<[u32]>, Result<TyId, Failure>>,
  /// Complete slot lists of type aliases that declare bounds, pooled for the bounds pass.
  alias_slots: Vec<TyId>,
  /// Each bounded alias key's complete slot list in `alias_slots`.
  alias_slot_cache: BTreeMap<Box<[u32]>, PoolRange>,
  /// Each written occurrence of a bounded alias, with its complete slot list in `alias_slots`.
  alias_occurrence_slots: BTreeMap<TypeExprId, PoolRange>,
  /// The fills in progress, each as its definition, how many arguments the occurrence being filled
  /// writes, and the slot: exactly the keys of the fill frames on the stack.
  progress: BTreeSet<FillKey>,
  /// The frames of the tree being typed.
  frames: Vec<Frame>,
  /// The results of the occurrences being typed, and the slots of those being filled.
  values: Vec<Option<TyId>>,
  /// A fill table key being made: one buffer for every key.
  key: Vec<u32>,
  /// Whether the tree being typed is written in the built-in library.
  library: bool,
  /// Whether the tree being typed is a type parameter's default.
  in_default: bool,
}

impl Typing<'_> {
  /// Types every tree, in id order: an occurrence no tree has typed yet is the root of the next.
  fn trees(&mut self) {
    for index in 0..self.builder.type_expr_count() {
      let root = TypeExprId::new(index);
      let Some(occurrence) = self.builder.occurrence(root) else {
        continue;
      };
      if occurrence.ty.is_some() {
        continue;
      }
      self.library = occurrence.location.source() < self.supplied;
      self.in_default = self.roots.binary_search(&root).is_ok();
      self.tree(root);
    }
  }

  /// Types the tree rooted at `root`, every occurrence of it for its own sake.
  fn tree(&mut self, root: TypeExprId) {
    self.frames.clear();
    self.values.clear();
    self.push(Of::Occurrence(root), None);
    self.walk();
  }

  /// Takes the walk's steps until its stack is empty.
  fn walk(&mut self) {
    while let Some(&frame) = self.frames.last() {
      match frame {
        Frame::Visit(visit) => self.visit(visit),
        Frame::Fill(fill) => self.filled(fill),
      }
    }
    debug_assert!(
      self.progress.is_empty(),
      "every fill a walk starts ends with it"
    );
  }

  /// Pushes the frame of `of`: typed for its own sake when `owner` is `None`, and otherwise a node
  /// of a default substituted for the occurrence at `owner` on the frame stack.
  fn push(&mut self, of: Of, owner: Option<u32>) {
    let start = dense(self.values.len());
    self.frames.push(Frame::Visit(Visit {
      of,
      start,
      next: 0,
      owner,
      step: Step::Children,
    }));
  }

  /// Enters `id`, a node of a default substituted for the occurrence at `owner` on the frame stack:
  /// one step of substitution, then what can be judged of it before its children are typed.
  fn enter(&mut self, id: TypeExprId, owner: u32) -> Result<(), Reason> {
    self.charge(1)?;
    self.admit(id, owner)?;
    self.push(Of::Occurrence(id), Some(owner));
    Ok(())
  }

  /// Spends `steps` of substitution, or spends none and answers that the budget cannot pay them.
  fn charge(&mut self, steps: u32) -> Result<(), Reason> {
    if self.types.substitutions.charge(steps) {
      Ok(())
    } else {
      Err(Reason::Limit(Limit::Substitutions))
    }
  }

  /// Whether `id`, substituted for the occurrence at `owner`, can be built as it is written, as far
  /// as that is known before its children are typed: it fails on what typing it for its own sake
  /// would report.
  fn admit(&self, id: TypeExprId, owner: u32) -> Result<(), Reason> {
    let seen = self.seen(id).ok_or(Reason::Unusable)?;
    let usable = match seen.written {
      Written::Unresolved => false,
      Written::List(_) => true,
      // A parameter of the definition whose slots it reads.
      Written::Param(TypeParamRef { def, index }) => {
        seen.args == 0
          && self.filled_def(owner) == Some(def)
          && index < self.builder.type_param_count(def)
      }
      Written::Named(def) => match self.builder.non_zero_of(id) {
        Some(_) => seen.args == 0,
        None => seen.args <= self.builder.type_param_count(def) && seen.args >= self.least(def),
      },
      Written::Alias(def) => {
        !self.cyclic.contains(&def)
          && self.builder.def_aliased(def).is_some()
          && seen.args <= self.builder.type_param_count(def)
          && seen.args >= self.least(def)
      }
    };
    if usable {
      Ok(())
    } else {
      Err(Reason::Unusable)
    }
  }

  /// The definition named by the occurrence at `at` on the frame stack.
  fn filled_def(&self, at: u32) -> Option<DefId> {
    let Some(Frame::Visit(visit)) = self.frames.get(at as usize) else {
      return None;
    };
    match self.seen_of(visit.of)?.written {
      Written::Named(def) | Written::Alias(def) => Some(def),
      Written::Param(_) | Written::List(_) | Written::Unresolved => None,
    }
  }

  /// What typing reads of the occurrence `id`.
  fn seen(&self, id: TypeExprId) -> Option<Seen> {
    let occurrence = self.builder.occurrence(id)?;
    Some(Seen {
      written: occurrence.written,
      args: dense(occurrence.args.len()),
      non_null: occurrence.non_null,
      location: occurrence.location,
      application: false,
    })
  }

  /// What typing reads of what a frame types: an occurrence's row, or an application's, which
  /// names its directive, nullable, at its path.
  fn seen_of(&self, of: Of) -> Option<Seen> {
    let application = match of {
      Of::Occurrence(id) => return self.seen(id),
      Of::Application(application) => application,
      Of::BareAlias(def, location) => {
        return Some(Seen {
          written: Written::Alias(def),
          args: 0,
          non_null: false,
          location,
          application: false,
        });
      }
      Of::BareNamed(def, location) => {
        return Some(Seen {
          written: Written::Named(def),
          args: 0,
          non_null: false,
          location,
          application: false,
        });
      }
      Of::Silent(SilentType {
        def,
        alias,
        written,
        non_null,
      }) => {
        return Some(Seen {
          written: if alias {
            Written::Alias(def)
          } else {
            Written::Named(def)
          },
          args: written,
          non_null,
          location: Location::entire(0),
          application: false,
        });
      }
    };
    let Applied {
      directive: Resolution::Resolved(directive),
      written: args,
      at: location,
    } = self.builder.applied(application)?
    else {
      return None;
    };
    Some(Seen {
      written: Written::Named(directive),
      args,
      non_null: false,
      location,
      application: true,
    })
  }

  /// The written child of what `of` types at `next`: an occurrence's argument there, or, for a
  /// list, its element. An application has none: its written type arguments are typed before it.
  fn child(&self, of: Of, next: u32) -> Option<TypeExprId> {
    let Of::Occurrence(id) = of else {
      return None;
    };
    let occurrence = self.builder.occurrence(id)?;
    match occurrence.written {
      Written::List(element) => (next == 0).then_some(element),
      Written::Named(_) | Written::Alias(_) | Written::Param(_) | Written::Unresolved => {
        occurrence.args.get(next as usize).copied()
      }
    }
  }

  /// Takes the next step of `visit`, the frame on top of the stack.
  fn visit(&mut self, visit: Visit) {
    match visit.step {
      Step::Children => match self.child(visit.of, visit.next) {
        Some(child) => {
          self.set_top(Visit {
            next: visit.next.saturating_add(1),
            ..visit
          });
          match visit.owner {
            None => self.push(Of::Occurrence(child), None),
            // A node of a default fails at once, and takes the occurrence its tree fills with it.
            Some(owner) => {
              if let Err(reason) = self.enter(child, owner) {
                self.fail(owner, reason);
              }
            }
          }
        }
        None => self.finish(visit),
      },
      Step::Filling(order) => self.order(visit, order),
      Step::Waiting(slot) => self.read(visit, slot),
      Step::Expanding => self.expanded(visit),
    }
  }

  /// Replaces the frame on top of the stack, an occurrence's, with `visit`.
  fn set_top(&mut self, visit: Visit) {
    if let Some(top) = self.frames.last_mut() {
      *top = Frame::Visit(visit);
    }
  }

  /// Completes `visit`, every written child of which is typed, by what it names.
  fn finish(&mut self, visit: Visit) {
    let Some(seen) = self.seen_of(visit.of) else {
      return self.unusable(visit);
    };
    match seen.written {
      // Name resolution reported it, and typed for its own sake it says nothing more. A default's
      // node never gets here: it fails when it is entered.
      Written::Unresolved => self.unusable(visit),
      Written::List(_) => self.list(visit, seen),
      Written::Param(TypeParamRef { def, index }) => match visit.owner {
        None => self.param(visit, seen, def, index),
        Some(_) => self.read(visit, index),
      },
      // An application names a directive, which is no alias.
      Written::Named(def) => match visit.of {
        Of::Occurrence(id) => match self.builder.non_zero_of(id) {
          Some(primitive) => self.alias(visit, seen, def, primitive),
          None => self.named(visit, seen, def),
        },
        Of::Application(_) | Of::BareAlias(..) | Of::BareNamed(..) | Of::Silent(_) => {
          self.named(visit, seen, def)
        }
      },
      Written::Alias(def) => self.type_alias(visit, seen, def),
    }
  }

  /// Completes `visit`, an occurrence of the type alias `def` whose written arguments are typed:
  /// its count, its written slots, the memo table, then filling omitted defaults and substituting
  /// its aliased type.
  fn type_alias(&mut self, visit: Visit, seen: Seen, def: DefId) {
    let count = self.builder.type_param_count(def);
    let least = self.least(def);
    if seen.args > count || seen.args < least {
      if visit.owner.is_none() {
        self.report_count(seen, def, count, least);
      }
      return self.unusable(visit);
    }
    let start = visit.start as usize;
    if let Some(unresolved) = self.types.derived.interned_unresolved()
      && self
        .values
        .get(start..)
        .unwrap_or_default()
        .contains(&Some(unresolved))
    {
      return self.unusable(visit);
    }
    if self.cyclic.contains(&def) {
      return self.unusable(visit);
    }
    let Some(aliased) = self.builder.def_aliased(def) else {
      return self.unusable(visit);
    };
    self.key_of(def, visit.start, seen.args);
    match self.table.get(self.key.as_slice()).copied() {
      Some(Ok(expanded)) => {
        if visit.owner.is_none()
          && let Of::Occurrence(id) = visit.of
          && !self.builder.def_bounds(def).is_empty()
          && let Some(&range) = self.alias_slot_cache.get(self.key.as_slice())
        {
          self.alias_occurrence_slots.insert(id, range);
        }
        self.alias_typed(visit, seen, expanded);
      }
      Some(Err(failure)) => self.failed(visit, seen, def, failure),
      None => {
        if seen.args < count {
          let missing = count.saturating_sub(seen.args);
          if let Err(reason) = self.charge(missing) {
            let failure = Failure {
              reason,
              param: Some(seen.args),
            };
            self.store(def, visit.start, seen.args, Err(failure));
            return self.failed(visit, seen, def, failure);
          }
          let slots = self.values.len().saturating_add(missing as usize);
          self.values.resize(slots, None);
          self.set_top(Visit {
            step: Step::Filling(seen.args),
            ..visit
          });
        } else {
          let at = dense(self.frames.len().saturating_sub(1));
          self.set_top(Visit {
            step: Step::Expanding,
            ..visit
          });
          if let Err(reason) = self.enter(aliased, at) {
            self.fail(at, reason);
          }
        }
      }
    }
  }

  /// Finishes `visit`, a type alias whose aliased type's substituted expansion has completed on
  /// top of the value stack: records its complete slots when it has bounds, caches the expansion
  /// in the fill table, applies the occurrence's own `!`, and records any closed generic
  /// instantiation under the definition the expansion names.
  fn expanded(&mut self, visit: Visit) {
    let expanded = self.values.pop().flatten();
    let Some(seen) = self.seen_of(visit.of) else {
      return self.unusable(visit);
    };
    let Written::Alias(def) = seen.written else {
      return self.unusable(visit);
    };
    let Some(expanded) = expanded else {
      return self.unusable(visit);
    };
    if !self.builder.def_bounds(def).is_empty() {
      let count = self.builder.type_param_count(def);
      let from = visit.start as usize;
      let to = from.saturating_add(count as usize);
      let start = dense(self.alias_slots.len());
      if let Some(slice) = self.values.get(from..to) {
        self.alias_slots.extend(slice.iter().flatten().copied());
      }
      let range = PoolRange {
        start,
        end: dense(self.alias_slots.len()),
      };
      self.key_of(def, visit.start, seen.args);
      self
        .alias_slot_cache
        .insert(Box::from(self.key.as_slice()), range);
      if visit.owner.is_none()
        && let Of::Occurrence(id) = visit.of
      {
        self.alias_occurrence_slots.insert(id, range);
      }
    }
    self.store(def, visit.start, seen.args, Ok(expanded));
    self.alias_typed(visit, seen, expanded);
  }

  /// Completes `visit`, an occurrence of a type alias whose expansion before the occurrence's own
  /// `!` is `expanded`: applies `!` idempotently, and lists a closed generic named expansion under
  /// the definition it names.
  fn alias_typed(&mut self, visit: Visit, seen: Seen, expanded: TyId) {
    let ty = if seen.non_null {
      self.non_null_of(expanded)
    } else {
      expanded
    };
    if visit.owner.is_none()
      && matches!(visit.of, Of::Occurrence(_))
      && self.builder.ty_closed(ty)
      && let Some(Shape::Named(target)) = self.builder.ty_shape(ty)
      && self.builder.type_param_count(target) > 0
    {
      self.builder.push_instantiation(target, ty);
    }
    self.done(ty);
  }

  /// `visit` cannot be built as it is written. Typed for its own sake it is the unresolved type,
  /// what is wrong with it reported already, here or by an earlier phase; substituted, it fails,
  /// and takes with it the occurrence its tree fills.
  fn unusable(&mut self, visit: Visit) {
    match visit.owner {
      None => {
        let ty = self.unresolved();
        self.done(ty);
      }
      Some(owner) => self.fail(owner, Reason::Unusable),
    }
  }

  /// `visit`'s own type, written as `seen` says, passes `limit`. Typed for its own sake it is
  /// reported where it is written, and is the unresolved type; substituted, it fails.
  fn limited(&mut self, visit: Visit, seen: Seen, limit: Limit) {
    match visit.owner {
      None => {
        self.report_limit(seen, limit);
        let ty = self.unresolved();
        self.done(ty);
      }
      Some(owner) => self.fail(owner, Reason::Limit(limit)),
    }
  }

  /// Completes `visit`, a list whose element is typed: one level deeper than its element.
  fn list(&mut self, visit: Visit, seen: Seen) {
    let unresolved = self.types.derived.interned_unresolved();
    let element = self
      .values
      .get(visit.start as usize)
      .copied()
      .flatten()
      .filter(|ty: &TyId| Some(*ty) != unresolved);
    // An element that is unresolved makes the list so, with nothing more to say.
    let Some(element) = element else {
      return self.unusable(visit);
    };
    let depth = self.builder.ty_depth(element).saturating_add(1);
    if !self.library && depth > self.types.limits().max_generic_depth() {
      return self.limited(visit, seen, Limit::Depth);
    }
    let ty = self.builder.intern_list(element, seen.non_null);
    self.done(ty);
  }

  /// Completes `visit`, `def`'s type parameter `index` typed for its own sake: in a default's own
  /// tree too, the parameter itself, whatever its index.
  fn param(&mut self, visit: Visit, seen: Seen, def: DefId, index: u32) {
    if seen.args != 0 {
      self.report_arguments(seen.location, PARAM_ARGUMENTS, "remove the type arguments");
      return self.unusable(visit);
    }
    // A position past the definition's parameters is an extension's name past its target's list,
    // or a name a replaced built-in's list gave: lowering reported either.
    if index >= self.builder.type_param_count(def) {
      return self.unusable(visit);
    }
    let ty = self.builder.intern_param(def, index, seen.non_null);
    self.done(ty);
  }

  /// Completes `visit`, a type parameter substituted for the occurrence its tree fills: the type in
  /// that occurrence's slot `index`, in its non-null form when the parameter is written non-null.
  /// An empty slot is filled first, there and then, and this frame reads it once that fill ends.
  fn read(&mut self, visit: Visit, index: u32) {
    let Some(owner) = visit.owner else {
      return self.unusable(visit);
    };
    match (self.slot(owner, index), visit.step) {
      (Some(ty), _) => {
        let non_null = self
          .seen_of(visit.of)
          .is_some_and(|seen: Seen| seen.non_null);
        let ty = if non_null { self.non_null_of(ty) } else { ty };
        self.done(ty);
      }
      (None, Step::Children) => {
        self.set_top(Visit {
          step: Step::Waiting(index),
          ..visit
        });
        if let Err(reason) = self.fill(owner, index) {
          self.fail(owner, reason);
        }
      }
      // A fill that ends has filled its slot, and one that fails takes this frame with it.
      (None, Step::Filling(_) | Step::Waiting(_) | Step::Expanding) => {
        self.fail(owner, Reason::Unusable);
      }
    }
  }

  /// The type in slot `index` of the occurrence at `at` on the frame stack, once it is filled.
  fn slot(&self, at: u32, index: u32) -> Option<TyId> {
    let Some(Frame::Visit(visit)) = self.frames.get(at as usize) else {
      return None;
    };
    let position = (visit.start as usize).saturating_add(index as usize);
    self.values.get(position).copied().flatten()
  }

  /// Makes slot 0 of the occurrence of `def` whose slots start at `start` on the value stack its
  /// non-null form, when `def` stands for a collection and the slot holds a type: a set's element
  /// and a map's key are non-null however they are written or filled, so `HashSet<string>` and
  /// `HashSet<string!>` are one type. Every slot 0 a collection's occurrence has passes through
  /// here, written, an alias's or filled, before the fill table is asked and before anything reads
  /// it.
  fn key_non_null(&mut self, def: DefId, start: u32) {
    if self.builder.def_collection(def).is_none() {
      return;
    }
    let at = start as usize;
    let Some(Some(key)) = self.values.get(at).copied() else {
      return;
    };
    let key = self.non_null_of(key);
    if let Some(slot) = self.values.get_mut(at) {
      *slot = Some(key);
    }
  }

  /// Completes `visit`, an alias such as `NonZeroU32`: `non_zero`, `core`'s `NonZero`, of the
  /// primitive whose definition is `primitive`, interned here, before the alias's own type.
  fn alias(&mut self, visit: Visit, seen: Seen, non_zero: DefId, primitive: DefId) {
    if seen.args != 0 {
      if visit.owner.is_none() {
        self.report_arguments(
          seen.location,
          ALIAS_ARGUMENTS,
          "write the alias alone, or `NonZero` with its one type argument",
        );
      }
      return self.unusable(visit);
    }
    // `core`'s `NonZero` has the one parameter the alias fills.
    if self.builder.type_param_count(non_zero) != 1 {
      return self.unusable(visit);
    }
    let slot = self.builder.intern_named(primitive, &[], false);
    self.values.truncate(visit.start as usize);
    self.values.push(Some(slot));
    // The alias's slot is a written argument in all but its spelling.
    self.key_non_null(non_zero, visit.start);
    self.complete(visit, seen, non_zero, false);
  }

  /// Completes `visit`, an occurrence of `def` whose written arguments are typed: its count, its
  /// written slots, then the fill of those it leaves out, then its type.
  fn named(&mut self, visit: Visit, seen: Seen, def: DefId) {
    let count = self.builder.type_param_count(def);
    let least = self.least(def);
    // Three numbers: no parameter row is read.
    if seen.args > count || seen.args < least {
      if visit.owner.is_none() {
        self.report_count(seen, def, count, least);
      }
      return self.unusable(visit);
    }
    let start = visit.start as usize;
    // A written argument that is unresolved makes the occurrence so, with nothing more to say. A
    // default's node fails rather than be unresolved, so only one typed for its own sake meets one.
    if let Some(unresolved) = self.types.derived.interned_unresolved()
      && self
        .values
        .get(start..)
        .unwrap_or_default()
        .contains(&Some(unresolved))
    {
      return self.unusable(visit);
    }
    // A collection's key or element is non-null however it is written, before the fill table is
    // asked and before any default reads it.
    if seen.args != 0 {
      self.key_non_null(def, visit.start);
    }
    if seen.args < count {
      return self.lookup(visit, seen, def, count);
    }
    self.complete(visit, seen, def, false);
  }

  /// The slots `visit`, an occurrence of `def` with `count` type parameters, leaves out: the fill
  /// table first; on a miss, the charge, then the empty slots, which its order fills.
  fn lookup(&mut self, visit: Visit, seen: Seen, def: DefId, count: u32) {
    debug_assert!(
      !self.library,
      "a tree of the built-in library reads no fill table"
    );
    self.key_of(def, visit.start, seen.args);
    match self.table.get(self.key.as_slice()).copied() {
      Some(Ok(nullable)) => self.typed(visit, seen, def, nullable),
      Some(Err(failure)) => self.failed(visit, seen, def, failure),
      None => {
        // The charge pays for the slots before they are made, so a fill that fails at once leaves
        // none unpaid for.
        let missing = count.saturating_sub(seen.args);
        if let Err(reason) = self.charge(missing) {
          let failure = Failure {
            reason,
            param: Some(seen.args),
          };
          self.store(def, visit.start, seen.args, Err(failure));
          return self.failed(visit, seen, def, failure);
        }
        let slots = self.values.len().saturating_add(missing as usize);
        self.values.resize(slots, None);
        self.set_top(Visit {
          step: Step::Filling(seen.args),
          ..visit
        });
      }
    }
  }

  /// Fills the next empty slot of `visit`, which missed the fill table, from `order` on in index
  /// order; completes it once every slot is filled.
  fn order(&mut self, visit: Visit, order: u32) {
    let Some(seen) = self.seen_of(visit.of) else {
      return self.unusable(visit);
    };
    let (def, is_alias) = match seen.written {
      Written::Named(def) => (def, false),
      Written::Alias(def) => (def, true),
      _ => return self.unusable(visit),
    };
    let count = self.builder.type_param_count(def);
    let at = dense(self.frames.len().saturating_sub(1));
    let mut slot = order;
    // A slot a demand filled already is passed over.
    while slot < count && self.slot(at, slot).is_some() {
      slot = slot.saturating_add(1);
    }
    if slot >= count {
      if is_alias {
        let Some(aliased) = self.builder.def_aliased(def) else {
          return self.unusable(visit);
        };
        self.set_top(Visit {
          step: Step::Expanding,
          ..visit
        });
        if let Err(reason) = self.enter(aliased, at) {
          self.fail(at, reason);
        }
        return;
      }
      return self.complete(visit, seen, def, true);
    }
    self.set_top(Visit {
      step: Step::Filling(slot),
      ..visit
    });
    if let Err(reason) = self.fill(at, slot) {
      self.fail(at, reason);
    }
  }

  /// Starts filling slot `slot` of the occurrence at `at` on the frame stack: the written tree of
  /// that parameter's default is typed above a fill frame, substituted for the occurrence.
  fn fill(&mut self, at: u32, slot: u32) -> Result<(), Reason> {
    let Some(Frame::Visit(visit)) = self.frames.get(at as usize).copied() else {
      return Err(Reason::Unusable);
    };
    let seen = self.seen_of(visit.of).ok_or(Reason::Unusable)?;
    let (Written::Named(def) | Written::Alias(def)) = seen.written else {
      return Err(Reason::Unusable);
    };
    let key = FillKey {
      def,
      written: seen.args,
      slot,
    };
    // A key met twice on one chain would walk the same defaults to a third meeting, and on.
    if self.progress.contains(&key) {
      return Err(Reason::Cycle);
    }
    // Every parameter an occurrence leaves out has a default.
    let Some(WrittenParam {
      default: Some(default),
      ..
    }) = self.builder.type_param(def, slot)
    else {
      return Err(Reason::Unusable);
    };
    self.progress.insert(key);
    self.frames.push(Frame::Fill(Fill {
      frame: at,
      slot,
      key,
    }));
    self.enter(default, at)
  }

  /// Ends `fill`, the frame on top of the stack, whose default's tree is typed: that type, on top
  /// of the value stack, goes into the slot.
  fn filled(&mut self, fill: Fill) {
    let ty = self.values.pop().flatten();
    self.frames.pop();
    self.progress.remove(&fill.key);
    let Some(ty) = ty else {
      return self.fail(fill.frame, Reason::Unusable);
    };
    let Some(Frame::Visit(visit)) = self.frames.get(fill.frame as usize).copied() else {
      return;
    };
    let position = (visit.start as usize).saturating_add(fill.slot as usize);
    if let Some(slot) = self.values.get_mut(position) {
      *slot = Some(ty);
    }
    // A collection's key or element filled from a default is non-null before anything reads it.
    if fill.slot == 0 {
      self.key_non_null(fill.key.def, visit.start);
    }
  }

  /// The type of `visit`, an occurrence of `def` whose slots are all on the value stack: its depth
  /// checked, its instantiation counted and interned, then in the occurrence's nullness. `filled`
  /// when it missed the fill table, which then records what it came to.
  fn complete(&mut self, visit: Visit, seen: Seen, def: DefId, filled: bool) {
    let count = self.builder.type_param_count(def);
    let start = visit.start as usize;
    let end = start.saturating_add(count as usize);
    let slots: &[Option<TyId>] = self.values.get(start..end).unwrap_or_default();
    let filling = &mut self.types.derived.slots;
    filling.clear();
    filling.extend(slots.iter().flatten().copied());
    // Every slot is written or filled before this.
    if filling.len() != count as usize {
      return self.unusable(visit);
    }
    if count == 0 {
      let ty = self.builder.intern_named(def, &[], seen.non_null);
      return self.done(ty);
    }
    match self.instantiation(def) {
      Ok(nullable) => {
        if filled {
          self.store(def, visit.start, seen.args, Ok(nullable));
        }
        self.typed(visit, seen, def, nullable);
      }
      Err(limit) => {
        if filled {
          let failure = Failure {
            reason: Reason::Limit(limit),
            param: Some(count),
          };
          self.store(def, visit.start, seen.args, Err(failure));
        }
        self.limited(visit, seen, limit);
      }
    }
  }

  /// The nullable named type of `def` with the slots the type services hold, as
  /// `Derived::instantiation` completes it, for the tree being typed.
  fn instantiation(&mut self, def: DefId) -> Result<TyId, Limit> {
    self
      .types
      .derived
      .instantiation(self.builder, self.library, def)
  }

  /// Completes `visit`, an occurrence of the generic definition `def` whose instantiation is
  /// `nullable`: its own type is that, or that type's non-null form, and when it is typed for its
  /// own sake and names no type parameter, that type is one of `def`'s instantiations. An
  /// application's is no instantiation the program writes: those are its occurrences' types.
  fn typed(&mut self, visit: Visit, seen: Seen, def: DefId, nullable: TyId) {
    let ty = if seen.non_null {
      self.non_null_of(nullable)
    } else {
      nullable
    };
    if visit.owner.is_none() && matches!(visit.of, Of::Occurrence(_)) && self.builder.ty_closed(ty)
    {
      self.builder.push_instantiation(def, ty);
    }
    self.done(ty);
  }

  /// `visit`, an occurrence of `def` that leaves arguments out, cannot be filled, for `failure`.
  /// Typed for its own sake it reports why and is the unresolved type; substituted, it fails, and
  /// takes with it the occurrence its tree fills.
  fn failed(&mut self, visit: Visit, seen: Seen, def: DefId, failure: Failure) {
    match visit.owner {
      None => {
        self.report_failure(seen, def, failure);
        let ty = self.unresolved();
        self.done(ty);
      }
      Some(owner) => self.fail(owner, failure.reason),
    }
  }

  /// The occurrence at `at` on the frame stack fails for `reason`, which arose in the tree filling
  /// one of its slots, or in starting a fill of its own. Every frame above it ends, each fill frame
  /// taking its key out of the set; the occurrence, which was filling, records why in the fill
  /// table, at the slot its order had reached; then one typed for its own sake reports, and one
  /// substituted fails in turn, taking with it the occurrence its own tree fills.
  fn fail(&mut self, at: u32, reason: Reason) {
    let mut at = at as usize;
    loop {
      while self.frames.len() > at.saturating_add(1) {
        if let Some(Frame::Fill(fill)) = self.frames.pop() {
          self.progress.remove(&fill.key);
        }
      }
      let Some(Frame::Visit(visit)) = self.frames.last().copied() else {
        return;
      };
      let seen = self.seen_of(visit.of);
      let def = match seen {
        Some(Seen {
          written: Written::Named(def) | Written::Alias(def),
          ..
        }) => Some(def),
        _ => None,
      };
      let failure = Failure {
        reason,
        param: match visit.step {
          Step::Filling(order) => Some(order),
          Step::Expanding => None,
          Step::Children | Step::Waiting(_) => Some(0),
        },
      };
      if let (Step::Filling(_) | Step::Expanding, Some(def), Some(seen)) = (visit.step, def, seen) {
        self.store(def, visit.start, seen.args, Err(failure));
      }
      match visit.owner {
        None => {
          if let (Some(def), Some(seen)) = (def, seen) {
            self.report_failure(seen, def, failure);
          }
          let ty = self.unresolved();
          self.done(ty);
          return;
        }
        Some(owner) => {
          self.frames.pop();
          self.values.truncate(visit.start as usize);
          at = owner as usize;
        }
      }
    }
  }

  /// Records in the fill table what the occurrence of `def` came to whose slots start at `start` on
  /// the value stack, `written` of them written.
  fn store(&mut self, def: DefId, start: u32, written: u32, outcome: Result<TyId, Failure>) {
    debug_assert!(
      !self.library,
      "a tree of the built-in library writes no fill table"
    );
    self.key_of(def, start, written);
    self.table.insert(Box::from(self.key.as_slice()), outcome);
  }

  /// Makes `key` the fill table's key of an occurrence of `def` whose `written` slots start at
  /// `start` on the value stack: the definition, then each written slot's type.
  fn key_of(&mut self, def: DefId, start: u32, written: u32) {
    self.key.clear();
    self.key.push(def.get());
    let from = start as usize;
    let slots: &[Option<TyId>] = self
      .values
      .get(from..from.saturating_add(written as usize))
      .unwrap_or_default();
    for slot in slots {
      self.key.push(slot.map_or(u32::MAX, |ty: TyId| ty.get()));
    }
  }

  /// Completes the occurrence or the application on top of the stack with `ty`: its row is given
  /// it when it is typed for its own sake, and `ty` is left on the value stack for what holds it,
  /// or for the fill whose default it is.
  fn done(&mut self, ty: TyId) {
    let Some(Frame::Visit(visit)) = self.frames.pop() else {
      return;
    };
    if visit.owner.is_none() {
      match visit.of {
        Of::Occurrence(id) => self.builder.set_type_expr_ty(id, ty),
        Of::Application(application) => self.builder.set_application_ty(application, ty),
        Of::BareAlias(..) | Of::BareNamed(..) | Of::Silent(_) => {}
      }
    }
    self.values.truncate(visit.start as usize);
    self.values.push(Some(ty));
  }

  /// `ty`'s non-null form, made the first time it is asked for and remembered.
  fn non_null_of(&mut self, ty: TyId) -> TyId {
    self.types.derived.non_null_of(self.builder, ty)
  }

  /// The one unresolved type, interned the first time it is needed.
  fn unresolved(&mut self) -> TyId {
    self.types.derived.unresolved(self.builder)
  }

  /// The least number of type arguments `def` takes.
  fn least(&self, def: DefId) -> u32 {
    self.least.get(def.get() as usize).copied().unwrap_or(0)
  }

  /// Completes the type arguments of every application whose directive resolved and has a type
  /// parameter, and whose count its directive takes, in id order: typed as an occurrence of its
  /// directive would be, its written type arguments' types its first slots, the slots it leaves out
  /// filled from their defaults, its type the directive's named type with every slot, given to the
  /// application. It reports at the application's path, as an occurrence does where it is written.
  fn complete_applications(&mut self) {
    for index in 0..self.builder.application_count() {
      let application = ApplicationId::new(index);
      let Some(Applied {
        directive: Resolution::Resolved(directive),
        written,
        at,
      }) = self.builder.applied(application)
      else {
        continue;
      };
      let count = self.builder.type_param_count(directive);
      // Nothing to complete, or a count `applications` reported.
      if count == 0 || written > count || written < self.least(directive) {
        continue;
      }
      // What the last tree typed left.
      self.library = at.source() < self.supplied;
      self.in_default = false;
      self.frames.clear();
      self.values.clear();
      self.push(Of::Application(application), None);
      // Its written type arguments' types, each typed as an occurrence, are its first slots.
      for &arg in self.builder.application_type_args(application) {
        let typed = self
          .builder
          .occurrence(arg)
          .and_then(|occurrence| occurrence.ty);
        self.values.push(typed);
      }
      self.walk();
    }
  }

  /// Checks every application's count of type arguments against its directive's type parameters.
  fn applications(&mut self) {
    for index in 0..self.builder.application_count() {
      let Some(Applied {
        directive: Resolution::Resolved(directive),
        written,
        at,
      }) = self.builder.applied(ApplicationId::new(index))
      else {
        continue;
      };
      let count = self.builder.type_param_count(directive);
      let least = self.least(directive);
      if written > count || written < least {
        let message = counted("@", self.builder.def_name(directive), count, least, written);
        let defined = self.builder.def_location(directive);
        self.report_arity(at, message, defined);
      }
    }
  }

  /// Reports a count of type arguments, written as `seen` says, that `def`, with `count` type
  /// parameters of which every one from `least` on has a default, does not take.
  fn report_count(&mut self, seen: Seen, def: DefId, count: u32, least: u32) {
    let message = counted(
      sigil(seen),
      self.builder.def_name(def),
      count,
      least,
      seen.args,
    );
    let defined = self.builder.def_location(def);
    self.report_arity(seen.location, message, defined);
  }

  /// Reports `generic-arity` at `at`, saying `message` with its help, with a label at `defined`,
  /// the definition's name, when it has a position.
  fn report_arity(&mut self, at: Location, message: Message, defined: Location) {
    let kind = DiagnosticKind::GenericArity;
    let mut report = Diagnostic::builder(kind.code(), at)
      .severity(kind.severity())
      .message(message.text)
      .primary_label(kind.title())
      .help(message.help);
    // A primitive `core` materialises has no position of its own to point at.
    if !defined.is_entire() {
      report = report.label(defined, "defined here");
    }
    self.reporter.report(report.build());
  }

  /// Reports type arguments written at `at` on what takes none: `message` says what, and `help`
  /// what to write instead.
  fn report_arguments(&mut self, at: Location, message: &'static str, help: &'static str) {
    let kind = DiagnosticKind::GenericArity;
    self.reporter.report(
      Diagnostic::builder(kind.code(), at)
        .severity(kind.severity())
        .message(message)
        .primary_label(kind.title())
        .help(help)
        .build(),
    );
  }

  /// Reports each bound whose right side names a type alias that does not expand to an interface
  /// type: lowering defers that check until instantiation expands aliases.
  fn check_alias_bounds(&mut self) {
    let kind = DiagnosticKind::InvalidBound;
    for index in 0..self.builder.def_count() {
      let def = DefId::new(index);
      let count = self.builder.def_bounds(def).len();
      for at in 0..count {
        let Some(bound) = self.builder.def_bounds(def).get(at).copied() else {
          break;
        };
        let Some(occurrence) = self.builder.occurrence(bound.interface()) else {
          continue;
        };
        if !matches!(occurrence.written, Written::Alias(_)) {
          continue;
        }
        let Some(ty) = occurrence.ty else {
          continue;
        };
        let refused = match self.builder.ty_shape(ty) {
          Some(Shape::Unresolved) | None => false,
          Some(Shape::Named(target)) => {
            self.builder.def_kind(target) != Some(DefKind::Interface)
              || self.builder.ty_non_null(ty)
          }
          Some(Shape::List(_) | Shape::Param(_)) => true,
        };
        if refused {
          self.reporter.report(
            Diagnostic::builder(kind.code(), occurrence.location)
              .severity(kind.severity())
              .message(
                "a bound's right side is an interface or a marker, which the type parameter must \
                 implement",
              )
              .primary_label(kind.title())
              .help(
                "name an interface, as `where T: Node` does, or an interface with type arguments, \
                 as `where T: Comparable<T>` does",
              )
              .build(),
          );
        }
      }
    }
  }

  /// Reports an occurrence of `def`, written as `seen` says, that leaves a type argument out which
  /// cannot be filled, or whose alias expansion fails, for `failure`: past a limit,
  /// `resource-limit`; a cycle met inside a default's own tree, `generic-default`; an unusable
  /// default, `generic-arity`, with a label at the default of the slot its order had reached; an
  /// unusable alias expansion, silent because the aliased type reported it where it is written.
  fn report_failure(&mut self, seen: Seen, def: DefId, failure: Failure) {
    let cycle = match failure.reason {
      Reason::Limit(limit) => return self.report_limit(seen, limit),
      Reason::Cycle => true,
      Reason::Unusable => false,
    };
    let Some(param_index) = failure.param else {
      return;
    };
    let param = self.builder.type_param(def, param_index);
    let sigil = sigil(seen);
    let name = Excerpt(self.builder.def_name(def));
    let spelled = Excerpt(match param {
      Some(WrittenParam { name: sym, .. }) => self.builder.spelling(sym),
      None => &[],
    });
    if cycle && self.in_default {
      let message = format!(
        "`{name}` is written here without a type argument for `{spelled}`, and filling it from \
         its default leads back to a default being filled: the default this is written in can \
         never fill"
      );
      let kind = DiagnosticKind::GenericDefault;
      self.reporter.report(
        Diagnostic::builder(kind.code(), seen.location)
          .severity(kind.severity())
          .message(message)
          .primary_label(kind.title())
          .help("write every type argument here, or remove the default this is written in")
          .build(),
      );
      return;
    }
    let message = format!(
      "`{sigil}{name}` is written without a type argument for `{spelled}`, and the default of \
       `{spelled}` cannot fill it here"
    );
    let default = param
      .and_then(|param: WrittenParam| param.default)
      .and_then(|root: TypeExprId| self.builder.occurrence(root))
      .map(|occurrence| occurrence.location);
    let kind = DiagnosticKind::GenericArity;
    let mut report = Diagnostic::builder(kind.code(), seen.location)
      .severity(kind.severity())
      .message(message)
      .primary_label(kind.title())
      .help("write the type argument, or correct the default that cannot fill it");
    if let Some(at) = default {
      report = report.label(at, "this default cannot fill it");
    }
    self.reporter.report(report.build());
  }

  /// Reports, where `seen` is written, a type that cannot be built because it passes `limit`: an
  /// occurrence's, or an application's, which names its directive. Once for each place and limit,
  /// as every phase says a `resource-limit`.
  fn report_limit(&mut self, seen: Seen, limit: Limit) {
    if matches!(
      self.frames.first(),
      Some(Frame::Visit(Visit {
        of: Of::Silent(_),
        ..
      }))
    ) {
      return;
    }
    if !self.types.say_limit(seen.location, Spent::Built(limit)) {
      return;
    }
    let limits = self.types.limits();
    let (what, above) = match seen.written {
      Written::Named(directive) if seen.application => (
        format!(
          "this application of `@{}`",
          Excerpt(self.builder.def_name(directive))
        ),
        ", an application being typed a level above its type arguments",
      ),
      _ => (String::from("this type"), ""),
    };
    let (message, help) = match limit {
      Limit::Depth => (
        format!(
          "{what} nests deeper than `Limits::max_generic_depth`, {}, admits{above}",
          limits.max_generic_depth()
        ),
        "raise the bound with `Limits::with_max_generic_depth`, or nest types less deeply",
      ),
      Limit::Instantiations => (
        format!(
          "{what} is one more instantiation of a generic definition than \
           `Limits::max_instantiations`, {}, admits",
          limits.max_instantiations()
        ),
        "raise the bound with `Limits::with_max_instantiations`, or instantiate fewer types",
      ),
      Limit::Substitutions => {
        if matches!(seen.written, Written::Alias(_)) {
          (
            format!(
              "expanding {what} takes more steps of substitution than `Limits::max_substitutions`, \
               {}, admits",
              limits.max_substitutions()
            ),
            "raise the bound with `Limits::with_max_substitutions`, or simplify the type alias",
          )
        } else {
          (
            format!(
              "filling the type arguments {what} leaves out takes more steps of substitution than \
               `Limits::max_substitutions`, {}, admits",
              limits.max_substitutions()
            ),
            "raise the bound with `Limits::with_max_substitutions`, or write the type arguments out",
          )
        }
      }
    };
    let kind = DiagnosticKind::ResourceLimit;
    self.reporter.report(
      Diagnostic::builder(kind.code(), seen.location)
        .severity(kind.severity())
        .message(message)
        .primary_label(kind.title())
        .help(help)
        .build(),
    );
  }
}

/// What names the definition `seen` names in a report: `@` before a directive an application
/// applies, as it is written there, and nothing before a type.
fn sigil(seen: Seen) -> &'static str {
  if seen.application { "@" } else { "" }
}

/// What a count of type arguments says, and its help: how many type arguments `name`, written
/// after `sigil`, takes, and how many, `written`, are. `name` has `count` type parameters and takes
/// at least `least`, so `written` is above `count` or below `least`, and the message says the side
/// of the count that failed: "at most" or "at least" where the two differ, and the one number
/// where they are one. Each is true however the definition's defaults are written, where a range
/// from `least` to `count` would not be: `scalar R<A, B = C, C = B>` takes at least one type
/// argument, and a use that writes one cannot be filled either, its `B` and `C` needing each other.
fn counted(sigil: &str, name: &[u8], count: u32, least: u32, written: u32) -> Message {
  let name = Excerpt(name);
  let verb = if written == 1 { "is" } else { "are" };
  if count == 0 {
    return Message {
      text: format!("`{sigil}{name}` takes no type argument, and {written} {verb} written"),
      help: Cow::Borrowed("remove the type arguments"),
    };
  }
  let (side, taken) = if least == count {
    ("", count)
  } else if written > count {
    ("at most ", count)
  } else {
    ("at least ", least)
  };
  let arguments = if taken == 1 {
    "type argument"
  } else {
    "type arguments"
  };
  Message {
    text: format!("`{sigil}{name}` takes {side}{taken} {arguments}, and {written} {verb} written"),
    help: Cow::Borrowed(COUNT_HELP),
  }
}
