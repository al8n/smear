//! `new` constructors (design §7.3) and the greatest fixed point for `new`'s `const`ness
//! (plan §1 row 21).

use std::{
  collections::{BTreeMap, BTreeSet},
  sync::Arc,
};

use proc_macro2::Span;
use smear_compiler::graphqlx::{
  Collection, Def, DefId, MemberId, Model, ObjectEntry, SourceMap, TyKind, ValueId, ValueKind,
};
use syn::{Ident, Type, parse_quote};
use vitrina_codegen::{CtorModel, Family};

use crate::{
  RustType, Shape, base,
  base::RustAttrs,
  facts::{self, Facts},
  kinds::families::Claims,
  names::Names,
  rust_type::{Leaf, Lower, MapKind, SetKind},
  values::{is_null_value, opaque_recipe, routed_literal_text, routed_primitive, substitute_lower},
  walk::{Disposition, Kind},
};

/// Documentation line stating the field-order hazard on every generated `new` (design §7.3).
pub(crate) const ORDER_HAZARD_DOC: &str = "Parameters follow the schema's field order; reordering \
  fields of the same Rust type changes the argument order without a compile error.";

/// Whether `member_id` is written as a bare nullable type parameter `T` (design §7.3, CG2):
/// always a parameter of `new`, never given `Option::None` or a lowered default.
pub(crate) fn is_bare_param(model: &Model, member_id: MemberId) -> bool {
  let member = model.member(member_id);
  if crate::types::position_repr(model, member).is_some() {
    return false;
  }
  let Some(expr_id) = member.ty() else {
    return false;
  };
  let ty = model.ty(model.type_expr(expr_id).ty());
  matches!(ty.kind(), TyKind::Param(_)) && !ty.non_null()
}

/// Whether `member_id` is a parameter of its owner struct's `new(...)` constructor (design §7.3):
/// a bare type parameter `T`, or a non-null field with no default of its own (`@rust(default:)` or
/// `Member::default()`).
pub(crate) fn is_new_param(model: &Model, rust_attrs: &RustAttrs, member_id: MemberId) -> bool {
  if is_bare_param(model, member_id) {
    return true;
  }
  let member = model.member(member_id);
  if rust_attrs.default(member_id).is_some() || member.default().is_some() {
    return false;
  }
  let Some(expr_id) = member.ty() else {
    return false;
  };
  model.ty(model.type_expr(expr_id).ty()).non_null()
}

/// Shared read-only tables consulted while analysing default-value `const`ness and eager
/// constructor calls.
struct ConstEnv<'a> {
  model: &'a Model,
  sources: &'a SourceMap,
  names: &'a Names,
  rust_attrs: &'a RustAttrs,
  facts: &'a Facts,
  field_types: &'a BTreeMap<MemberId, RustType>,
  claims: &'a Claims,
  new_params: &'a [Vec<MemberId>],
}

/// Precomputed `new` constness, first non-const default field, ordered `new` parameter lists, and
/// eager constructor call cycles across emitted non-`@oneOf` structs (plan §1 row 21).
pub(crate) struct Ctors {
  const_structs: BTreeSet<DefId>,
  first_non_const: BTreeMap<DefId, MemberId>,
  /// Ordered `new(...)` parameter `MemberId`s per definition, indexed by `DefId::get()`.
  new_params: Vec<Vec<MemberId>>,
  /// Tarjan SCC id per emitted struct in the eager `new` call graph (`u32::MAX` if absent).
  scc_id: Vec<u32>,
}

impl Ctors {
  /// Empty table before analysis runs.
  pub(crate) fn empty() -> Self {
    Self {
      const_structs: BTreeSet::new(),
      first_non_const: BTreeMap::new(),
      new_params: Vec::new(),
      scc_id: Vec::new(),
    }
  }

  /// Computes `new`'s `const`ness, cached `new` parameter lists, and eager constructor call SCCs
  /// across all emitted non-`@oneOf` structs without recursion (plan §1 row 21; Review Focus 3).
  #[allow(
    clippy::too_many_arguments,
    reason = "Stage 10.5 reads the immutable tables assembled before hooks run"
  )]
  pub(crate) fn build(
    model: &Model,
    sources: &SourceMap,
    dispositions: &[Disposition],
    names: &Names,
    rust_attrs: &RustAttrs,
    facts: &Facts,
    field_types: &BTreeMap<MemberId, RustType>,
    claims: &Claims,
  ) -> Self {
    let def_count = model.defs().len() as usize;
    let mut new_params: Vec<Vec<MemberId>> = vec![Vec::new(); def_count];

    // Start at top: every emitted non-`@oneOf` struct is optimistically `const`.
    let mut is_const = BTreeSet::new();
    let mut emitted_structs: Vec<DefId> = Vec::new();
    let mut struct_fields: Vec<(DefId, Vec<MemberId>)> = Vec::new();

    for def_id in model.defs() {
      let def = model.def(def_id);
      let members: Vec<MemberId> = match dispositions.get(def_id.get() as usize).copied() {
        Some(Disposition::Emit(Kind::Object)) => def.fields().into_iter().collect(),
        Some(Disposition::Emit(Kind::InputObject)) if !base::is_one_of(model, sources, def) => {
          def.input_fields().into_iter().collect()
        }
        _ => continue,
      };
      new_params[def_id.get() as usize] = members
        .iter()
        .copied()
        .filter(|&id| is_new_param(model, rust_attrs, id))
        .collect();
      is_const.insert(def_id);
      emitted_structs.push(def_id);
      struct_fields.push((def_id, members));
    }

    let env = ConstEnv {
      model,
      sources,
      names,
      rust_attrs,
      facts,
      field_types,
      claims,
      new_params: &new_params,
    };

    struct FieldConst {
      member: MemberId,
      intrinsically_const: bool,
      called_news: Vec<DefId>,
    }

    let mut summaries: BTreeMap<DefId, Vec<FieldConst>> = BTreeMap::new();
    let mut callers: BTreeMap<DefId, Vec<DefId>> = BTreeMap::new();
    let mut eager_adj: Vec<Vec<DefId>> = vec![Vec::new(); def_count];
    let mut queue: Vec<DefId> = Vec::new();

    for &(def_id, ref members) in &struct_fields {
      let mut list = Vec::new();
      let mut seen_eager = BTreeSet::new();
      for &member_id in members {
        if is_bare_param(model, member_id) {
          continue;
        }
        if rust_attrs.default(member_id).is_some() {
          list.push(FieldConst {
            member: member_id,
            intrinsically_const: false,
            called_news: Vec::new(),
          });
          if is_const.remove(&def_id) {
            queue.push(def_id);
          }
          continue;
        }
        let Some(value_id) = model.member(member_id).default() else {
          continue;
        };
        let Some(rt) = field_types.get(&member_id) else {
          continue;
        };
        let mut called_news = Vec::new();
        let ok = analyze_field_default(&env, value_id, rt, &mut called_news);
        for &callee in &called_news {
          if seen_eager.insert(callee) {
            eager_adj[def_id.get() as usize].push(callee);
          }
          if ok {
            callers.entry(callee).or_default().push(def_id);
          }
        }
        if !ok && is_const.remove(&def_id) {
          queue.push(def_id);
        }
        list.push(FieldConst {
          member: member_id,
          intrinsically_const: ok,
          called_news,
        });
      }
      summaries.insert(def_id, list);
    }

    // Propagate non-constness backwards along `caller -> callee::new` edges in O(V + E).
    while let Some(non_const) = queue.pop() {
      if let Some(dependents) = callers.get(&non_const) {
        for &caller in dependents {
          if is_const.remove(&caller) {
            queue.push(caller);
          }
        }
      }
    }

    // Record the first field in member order whose default made each non-const struct non-const.
    let mut first_non_const = BTreeMap::new();
    for (def_id, fields) in summaries {
      if is_const.contains(&def_id) {
        continue;
      }
      if let Some(first) = fields.into_iter().find(|fc| {
        !fc.intrinsically_const
          || fc
            .called_news
            .iter()
            .any(|callee| !is_const.contains(callee))
      }) {
        first_non_const.insert(def_id, first.member);
      }
    }

    let scc_id = compute_sccs(def_count, &emitted_structs, &eager_adj);

    Self {
      const_structs: is_const,
      first_non_const,
      new_params,
      scc_id,
    }
  }

  /// Whether `def`'s `new` constructor is `const`.
  pub(crate) fn is_const(&self, def: DefId) -> bool {
    self.const_structs.contains(&def)
  }

  /// The first field whose default made `def`'s `new` non-`const`, if any.
  pub(crate) fn first_non_const(&self, def: DefId) -> Option<MemberId> {
    self.first_non_const.get(&def).copied()
  }

  /// The precomputed ordered `new(...)` parameter `MemberId`s of `def`.
  pub(crate) fn new_params(&self, def: DefId) -> &[MemberId] {
    self
      .new_params
      .get(def.get() as usize)
      .map_or(&[], Vec::as_slice)
  }

  /// Whether calling `callee::new` while initializing `caller::new` participates in a recursive
  /// constructor cycle (self-call or mutual SCC in the eager `new` call graph).
  pub(crate) fn is_cyclic_call(&self, caller: DefId, callee: DefId) -> bool {
    if caller == callee {
      return true;
    }
    let c = self
      .scc_id
      .get(caller.get() as usize)
      .copied()
      .unwrap_or(u32::MAX);
    let t = self
      .scc_id
      .get(callee.get() as usize)
      .copied()
      .unwrap_or(u32::MAX);
    c != u32::MAX && c == t
  }
}

/// Builds the `CtorModel` named `new` for `def` (design §7.3).
///
/// Returns `(ctor, item_too_many_args)`: when the struct has `Init::Value` fields and `> 7`
/// parameters, vitrina emits a `__vitrina_ctor_0` helper carrying its own
/// `#[allow(clippy::too_many_arguments)]` alongside the ctor's attrs, which would trip
/// `clippy::duplicated_attributes`; in that case the caller attaches the allow to the struct item
/// instead (which vitrina forwards to the `impl` block without duplicating on the helper).
pub(crate) fn build_new(
  model: &Model,
  rust_attrs: &RustAttrs,
  ctors: &Ctors,
  def: Def<'_>,
  ident: &Ident,
  members: &[MemberId],
  has_init_value: bool,
) -> (CtorModel, bool) {
  let param_count = members
    .iter()
    .filter(|&&id| is_new_param(model, rust_attrs, id))
    .count();
  let is_const = ctors.is_const(def.id());

  let mut ctor = CtorModel::new(Ident::new("new", Span::call_site()));
  if is_const {
    ctor.common_mut().set_constness(true);
  }
  let mut item_too_many_args = false;
  if param_count > 7 {
    if has_init_value {
      item_too_many_args = true;
    } else {
      ctor
        .common_mut()
        .push_attr(parse_quote!(#[allow(clippy::too_many_arguments)]));
    }
  }
  if param_count == 0 {
    ctor
      .common_mut()
      .push_attr(parse_quote!(#[allow(clippy::new_without_default)]));
  }

  let mut doc = format!("Creates a new `{ident}`.\n\n{ORDER_HAZARD_DOC}");
  for &member_id in members {
    if is_bare_param(model, member_id)
      && let Some(default_id) = model.member(member_id).default()
    {
      let span = crate::docs::inline_code_span(&schema_default_text(model, default_id));
      doc.push_str(&format!(
        "\n\n`{}`: the schema's default is {span}.",
        model.member(member_id).name()
      ));
    }
  }
  if !is_const && let Some(non_const) = ctors.first_non_const(def.id()) {
    doc.push_str(&format!(
      "\n\nNot `const` because `{}`'s default is not `const`.",
      model.member(non_const).name()
    ));
  }
  ctor.common_mut().set_doc(doc);
  (ctor, item_too_many_args)
}

/// Renders the schema text of a bare-parameter default for `new`'s documentation (design §7.3,
/// CG2).
fn schema_default_text(model: &Model, value_id: ValueId) -> String {
  match model.value(value_id).kind() {
    ValueKind::Literal(lit) => lit.text().to_owned(),
    ValueKind::Null => String::from("null"),
    ValueKind::Bool(flag) => if flag { "true" } else { "false" }.to_owned(),
    ValueKind::Int(int) => int.text().to_owned(),
    ValueKind::Float(float) => float.text().to_owned(),
    ValueKind::String(text) => format!("{text:?}"),
    ValueKind::Char(ch) => format!("{ch:?}"),
    ValueKind::Enum(enum_ref) => model.member(enum_ref.value()).name().to_owned(),
    _ => String::from("…"),
  }
}

/// Explicit work-stack item for iterative field-default analysis using cursor frames for
/// collections so wide nullable literals stay O(depth) in stack space and O(1) in recipe clones.
enum ScanTask {
  Value(ValueId, Arc<Lower>),
  List {
    list_id: ValueId,
    elem: Arc<Lower>,
    next_idx: usize,
    len: usize,
  },
  Map {
    map_id: ValueId,
    key: Arc<Lower>,
    val: Arc<Lower>,
    next_idx: usize,
    len: usize,
  },
  Set {
    set_id: ValueId,
    member: Arc<Lower>,
    next_idx: usize,
    len: usize,
  },
}

/// Analyzes a field default's intrinsic `const`ness while collecting every eager `other::new` call
/// emitted during lowering (including through `Box`, non-empty collections, `@oneOf`, and non-const
/// builders), never descending into filled entries `new` already starts at the schema default.
fn analyze_field_default(
  env: &ConstEnv<'_>,
  value_id: ValueId,
  rt: &RustType,
  called_news: &mut Vec<DefId>,
) -> bool {
  let root = match rt.lower_arc() {
    Some(recipe) => recipe,
    None => opaque_recipe(rt),
  };
  let mut const_ok = true;
  let mut work: Vec<ScanTask> = vec![ScanTask::Value(value_id, root)];

  while let Some(task) = work.pop() {
    match task {
      ScanTask::List {
        list_id,
        elem,
        next_idx,
        len,
      } => {
        if next_idx < len
          && let ValueKind::List(items) = env.model.value(list_id).kind()
        {
          let item_id = items[next_idx];
          let item_recipe = Arc::clone(&elem);
          work.push(ScanTask::List {
            list_id,
            elem,
            next_idx: next_idx + 1,
            len,
          });
          work.push(ScanTask::Value(item_id, item_recipe));
        }
      }
      ScanTask::Map {
        map_id,
        key,
        val,
        next_idx,
        len,
      } => {
        if next_idx < len
          && let ValueKind::Map(entries) = env.model.value(map_id).kind()
        {
          let (k_id, v_id) = entries[next_idx];
          let k_recipe = Arc::clone(&key);
          let v_recipe = Arc::clone(&val);
          work.push(ScanTask::Map {
            map_id,
            key,
            val,
            next_idx: next_idx + 1,
            len,
          });
          work.push(ScanTask::Value(v_id, v_recipe));
          work.push(ScanTask::Value(k_id, k_recipe));
        }
      }
      ScanTask::Set {
        set_id,
        member,
        next_idx,
        len,
      } => {
        if next_idx < len
          && let ValueKind::Set(items) = env.model.value(set_id).kind()
        {
          let item_id = items[next_idx];
          let item_recipe = Arc::clone(&member);
          work.push(ScanTask::Set {
            set_id,
            member,
            next_idx: next_idx + 1,
            len,
          });
          work.push(ScanTask::Value(item_id, item_recipe));
        }
      }
      ScanTask::Value(val_id, recipe) => {
        let value = env.model.value(val_id);
        match recipe.as_ref() {
          Lower::Option(_, inner) => {
            if !is_null_value(value.kind()) {
              work.push(ScanTask::Value(val_id, Arc::clone(inner)));
            }
          }
          Lower::Box(inner) => {
            const_ok = false;
            work.push(ScanTask::Value(val_id, Arc::clone(inner)));
          }
          Lower::Vec(_, elem) => match value.kind() {
            ValueKind::List(items) if items.is_empty() => {}
            ValueKind::List(items) => {
              const_ok = false;
              work.push(ScanTask::List {
                list_id: val_id,
                elem: Arc::clone(elem),
                next_idx: 0,
                len: items.len(),
              });
            }
            _ => const_ok = false,
          },
          Lower::Leaf(leaf) => match leaf {
            Leaf::Bool
            | Leaf::Char
            | Leaf::Int { .. }
            | Leaf::Float(_)
            | Leaf::NonZero { .. }
            | Leaf::String
            | Leaf::Id
            | Leaf::Bytes => {}
            Leaf::Map {
              kind,
              key,
              value: val_lower,
              ..
            } => match value.kind() {
              ValueKind::Map(entries) if entries.is_empty() => {
                if *kind != MapKind::BTree {
                  const_ok = false;
                }
              }
              ValueKind::Map(entries) => {
                const_ok = false;
                work.push(ScanTask::Map {
                  map_id: val_id,
                  key: Arc::clone(key),
                  val: Arc::clone(val_lower),
                  next_idx: 0,
                  len: entries.len(),
                });
              }
              _ => const_ok = false,
            },
            Leaf::Set { kind, member, .. } => match value.kind() {
              ValueKind::Set(items) if items.is_empty() => {
                if *kind != SetKind::BTree {
                  const_ok = false;
                }
              }
              ValueKind::Set(items) => {
                const_ok = false;
                work.push(ScanTask::Set {
                  set_id: val_id,
                  member: Arc::clone(member),
                  next_idx: 0,
                  len: items.len(),
                });
              }
              _ => const_ok = false,
            },
            Leaf::Param { .. } => const_ok = false,
            Leaf::ExternGeneric {
              key,
              collection,
              args,
              ..
            } => match (collection, args.as_slice(), value.kind()) {
              (Some(Collection::Map), [key_lower, val_lower], ValueKind::Map(entries)) => {
                if entries.is_empty() {
                  if facts::std_map_kind(key) != Some(MapKind::BTree) {
                    const_ok = false;
                  }
                } else {
                  const_ok = false;
                  work.push(ScanTask::Map {
                    map_id: val_id,
                    key: Arc::clone(key_lower),
                    val: Arc::clone(val_lower),
                    next_idx: 0,
                    len: entries.len(),
                  });
                }
              }
              (Some(Collection::Set), [member], ValueKind::Set(items)) => {
                if items.is_empty() {
                  if facts::std_set_kind(key) != Some(SetKind::BTree) {
                    const_ok = false;
                  }
                } else {
                  const_ok = false;
                  work.push(ScanTask::Set {
                    set_id: val_id,
                    member: Arc::clone(member),
                    next_idx: 0,
                    len: items.len(),
                  });
                }
              }
              _ => const_ok = false,
            },
            Leaf::Routed { key, .. } => {
              if routed_primitive(key).is_none() {
                let literal_const = env
                  .facts
                  .get(key)
                  .filter(|info| {
                    info.literal().is_some()
                      && routed_literal_text(env.model, value.kind()).is_some()
                  })
                  .is_some_and(crate::TypeInfo::is_literal_const);
                if !literal_const {
                  const_ok = false;
                }
              }
            }
            Leaf::Generated { def, args, arg_tys } => match value.kind() {
              ValueKind::Enum(_) => {}
              ValueKind::Object(entries) => {
                let target = env.model.def(*def);
                if base::is_one_of(env.model, env.sources, target) {
                  if let [entry] = entries
                    && let Some(field_rt) = env.field_types.get(&entry.field())
                  {
                    let sub = match field_rt.lower_arc() {
                      Some(base_recipe) => {
                        substitute_lower(env.names, &base_recipe, *def, args, arg_tys)
                      }
                      None => opaque_recipe(field_rt),
                    };
                    work.push(ScanTask::Value(entry.value(), sub));
                  } else {
                    const_ok = false;
                  }
                } else {
                  enqueue_object(
                    env,
                    *def,
                    args,
                    arg_tys,
                    entries,
                    called_news,
                    &mut work,
                    &mut const_ok,
                  );
                }
              }
              _ => const_ok = false,
            },
          },
        }
      }
    }
  }

  const_ok
}

#[allow(
  clippy::too_many_arguments,
  reason = "passes analysis environment, instantiated generic arguments, object entries, and outputs"
)]
fn enqueue_object(
  env: &ConstEnv<'_>,
  def_id: DefId,
  args: &[Arc<Lower>],
  arg_tys: &[Type],
  entries: &[ObjectEntry],
  called_news: &mut Vec<DefId>,
  work: &mut Vec<ScanTask>,
  const_ok: &mut bool,
) {
  called_news.push(def_id);
  let params = env
    .new_params
    .get(def_id.get() as usize)
    .map_or(&[][..], Vec::as_slice);

  if !params.is_empty() {
    let mut by_field: BTreeMap<MemberId, ObjectEntry> = BTreeMap::new();
    for &entry in entries {
      by_field.insert(entry.field(), entry);
    }
    for &field_id in params {
      let Some(field_rt) = env.field_types.get(&field_id) else {
        *const_ok = false;
        continue;
      };
      let recipe = match field_rt.lower_arc() {
        Some(base_recipe) => substitute_lower(env.names, &base_recipe, def_id, args, arg_tys),
        None => opaque_recipe(field_rt),
      };
      let Some(entry) = by_field.get(&field_id) else {
        // Omitted bare parameters lower through the instantiated recipe: only an unboxed `Option`
        // (`Option::None`) is `const`; any outer `Box` (`@heap`) allocates and is non-`const`.
        if !(is_bare_param(env.model, field_id) && matches!(recipe.as_ref(), Lower::Option(_, _))) {
          *const_ok = false;
        }
        continue;
      };
      work.push(ScanTask::Value(entry.value(), recipe));
    }
  }

  for &entry in entries {
    let field_id = entry.field();
    if is_new_param(env.model, env.rust_attrs, field_id) {
      continue;
    }
    let written = entry.name().is_some();
    let has_rust_default = env.rust_attrs.default(field_id).is_some();
    if !written && !has_rust_default {
      continue;
    }
    let Some(plan) = env.claims.plan(field_id) else {
      *const_ok = false;
      continue;
    };
    let Some(field_rt) = env.field_types.get(&field_id) else {
      *const_ok = false;
      continue;
    };
    if is_null_value(env.model.value(entry.value()).kind()) {
      if !plan.is_const(Family::MaybeWith) {
        *const_ok = false;
      }
    } else {
      if !plan.is_const(Family::With) {
        *const_ok = false;
      }
      let recipe = match field_rt.lower_arc() {
        Some(base_recipe) => substitute_lower(env.names, &base_recipe, def_id, args, arg_tys),
        None => opaque_recipe(field_rt),
      };
      let unwrapped = match recipe.as_ref() {
        Lower::Option(_, inner) => Arc::clone(inner),
        _ => Arc::clone(&recipe),
      };
      work.push(ScanTask::Value(entry.value(), unwrapped));
    }
  }
}

/// Computes Tarjan strongly connected components iteratively in O(V + E) and constant call-stack
/// depth over the eager constructor call graph.
fn compute_sccs(def_count: usize, nodes: &[DefId], adj: &[Vec<DefId>]) -> Vec<u32> {
  const UNVISITED: u32 = u32::MAX;
  let mut index_of = vec![UNVISITED; def_count];
  let mut lowlink = vec![0u32; def_count];
  let mut on_stack = vec![false; def_count];
  let mut tarjan_stack: Vec<usize> = Vec::new();
  let mut scc_id = vec![UNVISITED; def_count];
  let mut next_index = 0u32;
  let mut next_scc = 0u32;
  let mut dfs: Vec<(usize, usize)> = Vec::new();

  for &start_def in nodes {
    let start = start_def.get() as usize;
    if index_of[start] != UNVISITED {
      continue;
    }
    index_of[start] = next_index;
    lowlink[start] = next_index;
    next_index += 1;
    tarjan_stack.push(start);
    on_stack[start] = true;
    dfs.push((start, 0));

    while let Some((v, edge_idx)) = dfs.last().copied() {
      let edges = &adj[v];
      if edge_idx < edges.len() {
        dfs.last_mut().expect("non-empty DFS stack").1 = edge_idx + 1;
        let w = edges[edge_idx].get() as usize;
        if w >= def_count {
          continue;
        }
        if index_of[w] == UNVISITED {
          index_of[w] = next_index;
          lowlink[w] = next_index;
          next_index += 1;
          tarjan_stack.push(w);
          on_stack[w] = true;
          dfs.push((w, 0));
        } else if on_stack[w] {
          lowlink[v] = lowlink[v].min(index_of[w]);
        }
      } else {
        if lowlink[v] == index_of[v] {
          let id = next_scc;
          next_scc += 1;
          while let Some(member) = tarjan_stack.pop() {
            on_stack[member] = false;
            scc_id[member] = id;
            if member == v {
              break;
            }
          }
        }
        dfs.pop();
        if let Some(&(parent, _)) = dfs.last() {
          lowlink[parent] = lowlink[parent].min(lowlink[v]);
        }
      }
    }
  }

  scc_id
}

/// Whether a field has a nullable (`Option`) shape (and is not a bare type parameter).
pub(crate) fn is_option_field(rt: &RustType) -> bool {
  matches!(rt.shape(), Shape::Option { .. })
}

#[cfg(test)]
mod tests;
