//! Identity `vitrina::Nullness<Scope>` impls emitted in the tree's root module after `Scope`
//! (design §5.4, §10.1; CG3, CG5).

use std::{
  collections::{BTreeMap, BTreeSet},
  rc::Rc,
};

use quote::quote;
use smear_compiler::graphqlx::{DefId, MemberId, Model, TypeExprId};
use syn::{Item, Path, Type, parse_quote};

use crate::{
  CodegenOptions, RustType,
  driver::Tables,
  facts,
  interfaces::marked,
  outline::Outline,
  rust_type::{Leaf, Lower},
  types::{
    generics::{Generics, generic_traits, has_trait_bound},
    impls::{Impls, applied_path},
    render::Render,
  },
  walk::{Disposition, Kind},
};

/// The root-module identity `vitrina::Nullness<Scope>` impls built from Stage 7's mapped types.
pub(crate) struct Identity {
  items: Vec<Item>,
}

impl Identity {
  /// An empty table, before Stage 7 runs.
  pub(crate) const fn empty() -> Self {
    Self { items: Vec::new() }
  }

  /// Builds the identity impls in the order Stage 7 first reaches each key (design §5.4, §10.1).
  #[allow(
    clippy::too_many_arguments,
    reason = "Stage 7.5 reads the immutable tables assembled before hooks run"
  )]
  pub(crate) fn build(
    model: &Model,
    tables: &Tables,
    param_defaults: &BTreeMap<(DefId, u32), RustType>,
    field_types: &BTreeMap<MemberId, RustType>,
    union_types: &BTreeMap<TypeExprId, RustType>,
    constant_types: &BTreeMap<DefId, RustType>,
    aliases: &BTreeMap<DefId, Result<RustType, String>>,
    options: &CodegenOptions,
  ) -> Self {
    let (outline, generics) = (tables.outline(), tables.generics());
    let mut collector = Collector {
      render: Render {
        model,
        tree: tables.tree(),
        names: tables.names(),
        options,
        from: None,
        qualified: None,
      },
      outline,
      generics,
      impls: Impls::new(),
      asked: BTreeMap::new(),
    };
    for id in model.defs() {
      let asked = marked::asked(tables, model.def(id), model);
      if !asked.is_empty() {
        collector.asked.insert(id, asked);
      }
    }

    for def_id in model.defs() {
      let def = model.def(def_id);
      match outline.disposition(def_id) {
        Disposition::Emit(
          // An interface's getters name the types of its fields.
          Kind::Object
          | Kind::InputObject { .. }
          | Kind::Union
          | Kind::Constant
          | Kind::Alias
          | Kind::Interface,
        ) => {}
        // An impl of a marker for its item, or for its Rust type, passes what an entry does.
        _ => {
          for (at, of) in generic_traits(model, def) {
            collector.walk_args(of, tables.trait_args(at));
          }
          continue;
        }
      }
      let emit_flags = crate::types::generics::emitted_default_flags(model, def, tables.sizes());
      // CG4 guarantees emitted parameter defaults only reference strictly earlier parameters, so
      // one forward pass resolves every chained default target in O(n).
      let mut resolved_defaults: Vec<Option<&RustType>> = vec![None; emit_flags.len()];

      for (idx, (param, &emitted)) in def.type_params().zip(emit_flags.iter()).enumerate() {
        #[cfg(test)]
        crate::steps::tick();
        if !emitted {
          continue;
        }
        if let Some(rt) = param_defaults.get(&(def_id, param.index())) {
          let inner = match rt.lower().as_ref() {
            Lower::Option(inner) | Lower::Presence(inner) => inner.as_ref(),
            other => other,
          };
          let terminal = match inner {
            Lower::Leaf(Leaf::Param { def, index, .. }) if *def == def_id => {
              let target = *index as usize;
              if target < idx {
                resolved_defaults[target]
              } else {
                None
              }
            }
            _ => Some(rt),
          };
          resolved_defaults[idx] = terminal;
          if generics.is_bounded(def_id, param.index())
            && let Some(target_rt) = terminal
          {
            collector.record_reached(target_rt.lower());
          }
          collector.walk_lower(rt.lower());
        }
      }

      for &member_id in outline.members(def_id) {
        #[cfg(test)]
        crate::steps::tick();
        if let Some(rt) = field_types.get(&member_id) {
          collector.walk_lower(rt.lower());
        }
      }
      for &field in outline.arguments(def_id) {
        for argument in outline.arguments_of(field) {
          #[cfg(test)]
          crate::steps::tick();
          if let Some(rt) = field_types.get(argument) {
            collector.walk_lower(rt.lower());
          }
        }
      }
      if let Some(rt) = constant_types.get(&def_id) {
        collector.walk_lower(rt.lower());
      }
      // It may be the one place that names a type.
      if let Some(Ok(rt)) = aliases.get(&def_id) {
        collector.walk_lower(rt.lower());
      }
      for member in def.union_members() {
        if let Some(rt) = union_types.get(member) {
          collector.walk_lower(rt.lower());
        }
      }
      for (at, of) in generic_traits(model, def) {
        collector.walk_args(of, tables.trait_args(at));
      }
    }

    // The impls of a value enum pass these, whether or not a position's own type still does.
    for id in tables.interfaces().ids() {
      for (at, _) in tables.interfaces().enums(id) {
        collector.walk_args(id, tables.instance_args(id, at).unwrap_or_default());
      }
    }

    let vitrina = options.vitrina();
    // Qualify with `self::` so a generic item parameter named `Scope` (or a scope marker configured
    // as `A0`) can never shadow the root module's scope marker inside an identity `impl`.
    let scope = crate::tree::scope_path(model, None, options.scope());
    let nullness: Path = parse_quote!(#vitrina::Nullness<#scope>);
    let Collector { render, impls, .. } = collector;
    let body = quote!(
      type NonNull = Self;
    );
    let items = impls.emit(&render, tables, &nullness, &body);
    Self { items }
  }

  /// The emitted `impl` items, in first-reached order.
  pub(crate) fn items(&self) -> &[Item] {
    &self.items
  }
}

struct Collector<'a> {
  /// The speller at the tree's root, where the impls stand.
  render: Render<'a>,
  outline: &'a Outline,
  generics: &'a Generics,
  impls: Impls,
  /// The type parameters of a definition that a Rust type holds, whose bound an impl of a marker for that
  /// type asks for.
  asked: BTreeMap<DefId, BTreeSet<u32>>,
}

impl Collector<'_> {
  /// Walks a type's recipe looking for occurrences of generic definitions whose bounded parameters
  /// receive type arguments.
  fn walk_lower(&mut self, lower: &Lower) {
    #[cfg(test)]
    crate::steps::tick();
    match lower {
      Lower::Option(inner) | Lower::Presence(inner) | Lower::Box(inner) | Lower::Vec(inner) => {
        self.walk_lower(inner);
      }
      Lower::Leaf(leaf) => match leaf {
        Leaf::Map { key, value, .. } => {
          self.walk_lower(key);
          self.walk_lower(value);
        }
        Leaf::Set { member, .. } => {
          self.walk_lower(member);
        }
        Leaf::Generated { def, args } | Leaf::Interface { def, args, .. } => {
          self.walk_args(*def, args);
        }
        Leaf::ExternGeneric { def, args, .. } => {
          for (index, arg) in (0..).zip(args) {
            if self
              .asked
              .get(def)
              .is_some_and(|asked| asked.contains(&index))
            {
              self.record_reached(arg);
            }
            self.walk_lower(arg);
          }
        }
        _ => {}
      },
    }
  }

  /// Walks `args`, those of the item or the trait of `def`.
  fn walk_args(&mut self, def: DefId, args: &[Rc<Lower>]) {
    for (index, arg) in (0..).zip(args) {
      if self.generics.is_bounded(def, index) {
        self.record_reached(arg);
      }
      self.walk_lower(arg);
    }
  }

  /// Records the concrete type inside `ty`'s outer `Option`s, which a hook's own type may hold:
  /// `Option` itself takes no identity impl.
  fn record_opaque(&mut self, mut ty: &Type) {
    while let Some(inner) = facts::unwrap_option_type(ty) {
      ty = inner;
    }
    if !facts::is_option_type(ty) {
      self.record_concrete(ty);
    }
  }

  /// Records a type reaching a bounded parameter (unwrapping outer `Option` and skipping `P`/`P!`).
  fn record_reached(&mut self, lower: &Lower) {
    // Unwrap outer `Option<T>`: vitrina's blanket `Option<T>` impl delegates to `T`.
    let inner = match lower {
      Lower::Option(inner) | Lower::Presence(inner) => inner.as_ref(),
      other => other,
    };

    match inner {
      // `P` and `P!` reach no key: `P` is bounded instead.
      Lower::Leaf(Leaf::Param { .. }) => {}
      // Its type parameters have no name in this tree. One that the schema bounds is well formed at
      // what is reached, and not at any argument.
      Lower::Leaf(Leaf::Generated { def, args })
        if !args.is_empty() && self.outline.place(*def).is_elsewhere() =>
      {
        let model = self.render.model;
        if has_trait_bound(model, model.def(*def)) && !inner.mentions_param() {
          if let Some(ty) = self.render.ty(inner) {
            self.impls.record_concrete(&ty);
          }
        } else if let Some((path, args)) = self.render.applied(inner) {
          self.impls.record_path(path, args.len());
        }
      }
      Lower::Leaf(Leaf::Generated { def, .. }) => {
        self.impls.record_generated(*def);
      }
      Lower::Vec(..)
      | Lower::Leaf(Leaf::Map { .. } | Leaf::Set { .. } | Leaf::ExternGeneric { .. }) => {
        if let Some((path, args)) = self.render.applied(inner) {
          self.impls.record_path(path, args.len());
        }
      }
      _ => {
        if let Some(ty) = self.render.ty(inner) {
          self.record_opaque(&ty);
        }
      }
    }
  }

  /// Records the concrete type `ty`. One whose path is a standard container's reaches the path: no
  /// container bounds its parameters.
  fn record_concrete(&mut self, ty: &Type) {
    if let Some((path, args)) = applied_path(ty)
      && facts::is_std_container(&path)
    {
      self.impls.record_path(path, args);
      return;
    }
    self.impls.record_concrete(ty);
  }
}

#[cfg(test)]
mod tests;
