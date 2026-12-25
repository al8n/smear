//! The impls of a marker with type parameters: one for each pair of a Rust type and a list of arguments.

use std::{
  collections::{BTreeMap, BTreeSet},
  rc::Rc,
};

use proc_macro2::Span;
use smear_compiler::graphqlx::{Def, DefId, DefKind, Diagnostic, Model, TypeExprId};
use syn::{Ident, Item, Type, ext::IdentExt, parse_quote};

use crate::{
  DiagnosticKind, GenCx,
  driver::Tables,
  facts::{canonical_path, unwrap_parens},
  interfaces::meet::{Meet, Side},
  rust_type::{Leaf, Lower},
  types::{
    InPlace, Reader,
    generics::{Generics, camel_params, declare, declare_impl, generic_traits},
    render::Render,
  },
  values::substitute_lower,
};

/// One impl of such a marker: the type it is for, and what it passes to the marker.
pub(crate) struct Pair {
  /// The definition that lists the marker, and its entry.
  pub(crate) of: DefId,
  pub(crate) at: TypeExprId,
  pub(crate) ty: Type,
  args: Vec<Rc<Lower>>,
  header: Header,
}

/// What stands after an `impl`.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Header {
  /// The generics of the definition's own item.
  Item,
  /// The definition's type parameters, for a type that no item of this run is.
  Given,
  /// Nothing.
  Closed,
}

/// Which types of a definition are asked for.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum Which {
  /// Its item, or an interface's value enums.
  Items,
  /// The Rust type that holds it in place of its item.
  InPlace,
}

/// The impls that the entry `at` of `of` asks for, for the types that `which` says, as the module `render`
/// writes for spells them.
pub(crate) fn pairs(
  tables: &Tables,
  render: &Render<'_>,
  of: DefId,
  at: TypeExprId,
  which: Which,
) -> Vec<Pair> {
  let def = render.model.def(of);
  let args = tables.trait_args(at);
  let named = def.type_params();
  let named = named.map(|param| tables.names().type_param(of, param.index()));
  // What has no name or no Rust type was reported.
  let Some(names) = named
    .collect::<Option<Vec<&Ident>>>()
    .filter(|_| !args.is_empty())
  else {
    return Vec::new();
  };
  let applied = |path: syn::Path| -> Type {
    if names.is_empty() {
      parse_quote!(#path)
    } else {
      parse_quote!(#path<#(#names),*>)
    }
  };
  let pair = |ty: Type, args: Vec<Rc<Lower>>, header: Header| Pair {
    of,
    at,
    ty,
    args,
    header,
  };
  if which == Which::InPlace {
    let routes = tables.routes().seen_by(Reader::Run);
    let held = routes.in_place(def, render).map(|(ty, _)| match ty {
      InPlace::Whole(ty) => ty,
      InPlace::Path(path, _) => applied(path),
    });
    let held = held.map(|ty| pair(ty, args.to_vec(), Header::Given));
    return held.into_iter().collect();
  }
  let place = tables.outline().place(of);
  if def.kind() == DefKind::Interface {
    if place.is_elsewhere() {
      let found = render.value(of, 0);
      let found = found.map(|path| pair(parse_quote!(#path), args.to_vec(), Header::Closed));
      return found.into_iter().collect();
    }
    let enums = tables.interfaces().enums(of).filter_map(|(instance, _)| {
      let path = render.value(of, instance)?;
      let own = tables.instance_args(of, instance)?;
      let args = args.iter().map(|arg| substitute_lower(arg, of, own));
      Some(pair(parse_quote!(#path), args.collect(), Header::Closed))
    });
    return enums.collect();
  }
  let header = if place.is_elsewhere() {
    Header::Given
  } else {
    Header::Item
  };
  let path = render.tree.path_to(render.model, render.from, of);
  let item = path.map(|path| pair(applied(path), args.to_vec(), header));
  item.into_iter().collect()
}

impl Pair {
  /// The type and the arguments, as the module `render` writes for spells them.
  pub(crate) fn types(&self, render: &Render<'_>) -> Option<Vec<Type>> {
    let args = self.args.iter().map(|arg| render.ty(arg));
    [Some(self.ty.clone())].into_iter().chain(args).collect()
  }

  /// The names of the type parameters that those may use.
  pub(crate) fn params(&self, render: &Render<'_>) -> Vec<String> {
    if self.header == Header::Closed {
      return Vec::new();
    }
    let params = render.model.def(self.of).type_params();
    let names = params.filter_map(|param| render.names.type_param(self.of, param.index()));
    names.map(|name| name.unraw().to_string()).collect()
  }

  /// The empty impl of `marker`; `None` when a name is missing, which was reported.
  pub(crate) fn item(&self, tables: &Tables, render: &Render<'_>, marker: DefId) -> Option<Item> {
    let def = render.model.def(self.of);
    let trait_ = render.trait_(marker, &self.args)?;
    let generics = match self.header {
      Header::Item => declare(tables, render, def, false)?,
      Header::Given => {
        let asked = asks_nullness(tables.generics(), marker, &self.args);
        declare_impl(tables, render, def, &asked)?
      }
      Header::Closed => syn::Generics::default(),
    };
    let camel = (self.header != Header::Closed)
      .then(|| camel_params(tables.names(), def))
      .flatten();
    let (open, _, clause) = generics.split_for_impl();
    let ty = &self.ty;
    Some(parse_quote!(#camel impl #open #trait_ for #ty #clause {}))
  }
}

/// The type parameters of `def`, by index, whose `Nullness` the impls of the markers that it lists ask for,
/// where a Rust type holds it in place of an item.
pub(crate) fn asked(tables: &Tables, def: Def<'_>, model: &Model) -> BTreeSet<u32> {
  let entries = generic_traits(model, def).filter(|&(_, of)| model.def(of).is_marker());
  let asked = entries.flat_map(|(at, of)| {
    let args = tables.trait_args(at);
    asks_nullness(tables.generics(), of, args)
  });
  asked.collect()
}

/// The type parameters, by index, whose `Nullness` an impl of `marker` at `args` leans on: it writes the
/// parameter's non-null form, or the parameter itself where a definition's own parameter has the bound.
fn asks_nullness(generics: &Generics, marker: DefId, args: &[Rc<Lower>]) -> BTreeSet<u32> {
  let mut out = BTreeSet::new();
  let place = |of: DefId, index: u32| generics.is_bounded(of, index);
  let mut stack: Vec<(&Lower, bool)> = (0..)
    .zip(args)
    .map(|(index, arg)| (arg.as_ref(), place(marker, index)))
    .collect();
  while let Some((lower, bounded)) = stack.pop() {
    #[cfg(test)]
    crate::steps::tick();
    match lower {
      // An `Option` has the bound when what it holds does.
      Lower::Option(inner) | Lower::Presence(inner) => stack.push((inner, bounded)),
      Lower::Box(inner) | Lower::Vec(inner) => stack.push((inner, false)),
      Lower::Leaf(Leaf::Param {
        index, non_null, ..
      }) => {
        if bounded || *non_null {
          out.insert(*index);
        }
      }
      Lower::Leaf(Leaf::Generated { def, args } | Leaf::Interface { def, args, .. }) => {
        let args = (0..).zip(args);
        stack.extend(args.map(|(index, arg)| (arg.as_ref(), place(*def, index))));
      }
      Lower::Leaf(Leaf::ExternGeneric { args, .. }) => {
        stack.extend(args.iter().map(|arg| (arg.as_ref(), false)));
      }
      Lower::Leaf(Leaf::Map { key, value, .. }) => {
        stack.extend([(key.as_ref(), false), (value.as_ref(), false)]);
      }
      Lower::Leaf(Leaf::Set { member, .. }) => stack.push((member, false)),
      Lower::Leaf(_) => {}
    }
  }
  out
}

/// The group of `ty`: two types of two groups are never one Rust type.
pub(crate) fn group(ty: &Type) -> String {
  match unwrap_parens(ty) {
    Type::Path(ty) if ty.qself.is_none() => String::from(canonical_path(&ty.path, 0).as_str()),
    Type::Array(_) => String::from("["),
    Type::Tuple(_) => String::from("("),
    Type::Reference(_) => String::from("&"),
    _ => String::new(),
  }
}

/// Those of `pairs` that each are an impl of their own, with a report of each that Rust would refuse beside
/// an earlier one. Each is compared with each before it whose type has the same outer path.
pub(crate) fn apart(render: &Render<'_>, pairs: Vec<Pair>) -> (Vec<Pair>, Vec<Diagnostic>) {
  let model = render.model;
  let mut groups: BTreeMap<String, Vec<(Side, DefId, TypeExprId)>> = BTreeMap::new();
  let (mut kept, mut reports) = (Vec::with_capacity(pairs.len()), Vec::new());
  for pair in pairs {
    let Some(types) = pair.types(render) else {
      continue;
    };
    let side = Side::read(&pair.params(render), &types);
    let earlier = groups.entry(group(&pair.ty)).or_default();
    let mut met = None;
    let mut same = false;
    for (one, of, at) in earlier.iter() {
      #[cfg(test)]
      crate::steps::tick();
      match one.meets(&side, *of == pair.of) {
        Meet::Same => {
          same = true;
          break;
        }
        Meet::Possible => met = met.or(Some((*of, *at))),
        Meet::Never => {}
      }
    }
    if same {
      continue;
    }
    if let Some((of, at)) = met {
      let kind = DiagnosticKind::Unsupported;
      reports.push(
        Diagnostic::builder(kind.code(), model.type_expr(pair.at).location())
          .severity(kind.severity())
          .message(format!(
            "`{}` and `{}` are one Rust type for some arguments, and Rust implements a trait once for a \
             type",
            headed(model.def(pair.of)),
            headed(model.def(of))
          ))
          .label(model.type_expr(at).location(), "the other entry")
          .help("list the marker once, or with arguments that are never one Rust type")
          .build(),
      );
      continue;
    }
    earlier.push((side, pair.of, pair.at));
    kept.push(pair);
  }
  (kept, reports)
}

/// `def`'s name, with its type parameters.
pub(crate) fn headed(def: Def<'_>) -> String {
  let params: Vec<&str> = def.type_params().map(|param| param.name()).collect();
  if params.is_empty() {
    String::from(def.name())
  } else {
    format!("{}<{}>", def.name(), params.join(", "))
  }
}

/// The name of the type parameter `index` of a definition whose own are no names of this tree's.
pub(crate) fn numbered(index: u32) -> Ident {
  Ident::new(&format!("A{index}"), Span::call_site())
}

/// The impls of `marker` for `pairs`, in the module being emitted, and a report of each that Rust would
/// refuse.
pub(crate) fn emit(cx: &mut GenCx<'_, '_>, marker: DefId, pairs: Vec<Pair>) -> Vec<Item> {
  let (tables, render) = (cx.tables(), cx.render());
  let (kept, reports) = apart(&render, pairs);
  let items = kept
    .iter()
    .filter_map(|pair| pair.item(tables, &render, marker))
    .collect();
  for report in reports {
    cx.report(report);
  }
  items
}
