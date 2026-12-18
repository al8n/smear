//! The one printing boundary every item crosses: a hook's, vitrina's and the base's own, each of
//! which can carry a schema's Rust syntax, through `@rust` and `@extern` strings among others.
//!
//! prettyplease prints an item only where it cannot read the item otherwise than rustc does:
//! where a walk of the item's tree finds no macro invocation, of any kind, no node syn keeps as
//! tokens for syntax it does not model, no group with no delimiter, and no attribute but the
//! built-ins syn models as typed syntax, [`TYPED_ATTRIBUTES`]: `cfg_attr` and every attribute whose
//! tokens are another's are out. prettyplease reads a macro by its name, which may be another's,
//! and an opaque attribute's tokens as it likes, so its text could differ from them in meaning or
//! not lex at all. Every other item is written from its tokens, by proc-macro2's `Display`, which
//! keeps apart the tokens that are not joint, and so lexes back to them.
//!
//! What prettyplease prints is parsed back and compared with the item:
//!
//! - exactly, token for token, for an item a derive outside std's built-ins can read, since that
//!   derive sees the whole item, its punctuation included;
//! - otherwise as a syntax tree, but for what prettyplease lays out where the grammar of a typed
//!   node makes it mean nothing: the trailing `,` or `+` of a list, which it writes where it breaks
//!   the list over lines and leaves out where it does not, the `,` after a match arm, an
//!   or-pattern's leading `|`, the `::` before the generic arguments of a path in a type, a bound
//!   or an impl's trait, an empty `<>`, and the spelling of a string literal, which a doc comment's
//!   text changes. syn writes back the `,` a one-element tuple needs, so a tuple that lost it is
//!   still a difference.
//!
//! A panic, which `catch_unwind` catches as the last net, a text that does not parse back, or a
//! difference keeps the item as written, as does a doc comment whose trailing spaces prettyplease
//! trims. smear-codegen's own items carry the punctuation prettyplease writes, so they print and
//! round-trip exactly.
//!
//! An item is printed at the depth it stands at, inside as many modules, so that prettyplease
//! indents it, a literal's lines and a comment's untouched. Printing recurses once for each of
//! those modules, so an item deeper than [`MAX_DEPTH`], which smear's default limits never place,
//! is kept as written. An item kept as written is one line of tokens, which a literal of more lines
//! continues.
//!
//! The default panic hook writes a caught panic's message to stderr before the fallback runs, and a
//! build that sets `panic = "abort"` loses the fallback with the process.

use std::panic::{self, AssertUnwindSafe};

use proc_macro2::{Delimiter, Span, TokenStream, TokenTree};
use quote::ToTokens;
use smear_compiler::graphqlx::Limits;
use syn::{
  AngleBracketedGenericArguments, Arm, AssocConst, AssocType, Attribute, BoundLifetimes,
  Constraint, Expr, ExprArray, ExprCall, ExprClosure, ExprMethodCall, ExprPath, ExprStruct,
  ExprTuple, FieldsNamed, FieldsUnnamed, ForeignItem, Generics, Ident, ImplItem, Item, ItemEnum,
  ItemImpl, ItemMod, ItemTrait, ItemTraitAlias, LifetimeParam, Lit, LitByteStr, LitCStr, LitStr,
  Macro, ParenthesizedGenericArguments, Pat, PatOr, PatSlice, PatStruct, PatTuple, PatTupleStruct,
  Path, PathArguments, PathSegment, PreciseCapture, PredicateLifetime, PredicateType, QSelf,
  Signature, Token, TraitBound, TraitItem, TraitItemType, Type, TypeFnPtr, TypeImplTrait,
  TypeParam, TypeParamBound, TypePath, TypeTraitObject, TypeTuple, UseGroup, Visibility,
  punctuated::Punctuated,
  visit::Visit,
  visit_mut::{self, VisitMut},
};

/// The name of the modules an item is printed inside, which no item of the output has.
const WRAPPER: &str = "__smear_codegen_print";

/// One level of indentation, as prettyplease writes it.
pub(crate) const INDENT: &str = "    ";

/// The deepest an item is printed at: smear's default
/// [`max_module_depth`](smear_compiler::graphqlx::Limits::max_module_depth), 64, and one more, for
/// the items of a module that deep. Under limits a caller raised, an item deeper than this is kept
/// as written, at the cost of its formatting and never of the stack.
pub(crate) const MAX_DEPTH: usize = 1 + Limits::new().max_module_depth() as usize;

/// The most stack one module an item is printed inside was measured to cost, in bytes, in the debug
/// profile: prettyplease's printing, the text parsed back, and the drops, as the `fragment`
/// module's measurement runs them. 33 026 on aarch64 macOS, rounded up to 33 KiB.
pub(crate) const MODULE_FRAME: usize = 33 << 10;

/// Whether `item` holds a group with no delimiter, `Delimiter::None`, anywhere in its tokens: what
/// a macro's `$e:expr` leaves, which no source spells. Parentheses in its place are right or wrong
/// by the grammar around them, `Array<(N)>` and `#[doc = (…)]` among the wrong, so such an item is
/// refused, not rewritten.
pub(crate) fn holds_invisible(item: &Item) -> bool {
  invisible(item.to_token_stream())
}

/// Whether `tokens` hold a group with no delimiter, at any depth, found with an explicit stack.
fn invisible(tokens: TokenStream) -> bool {
  let mut stack = vec![tokens.into_iter()];
  while let Some(mut trees) = stack.pop() {
    while let Some(tree) = trees.next() {
      if let TokenTree::Group(group) = tree {
        if group.delimiter() == Delimiter::None {
          return true;
        }
        stack.push(trees);
        stack.push(group.stream().into_iter());
        break;
      }
    }
  }
  false
}

/// `item`'s text, standing `depth` modules below the file's root: prettyplease's when that is safe
/// and faithful, and otherwise its tokens as written, as the module's docs say. Each line but a
/// literal's continuation is indented for `depth`, and the text ends in a newline.
pub(crate) fn item(item: &Item, depth: usize) -> String {
  if depth <= MAX_DEPTH
    && printable(item)
    && let Some(text) = pretty(item, depth)
  {
    return text;
  }
  written(item, depth)
}

/// `item`'s tokens as written, on one line indented for `depth`.
fn written(item: &Item, depth: usize) -> String {
  format!("{}{}\n", INDENT.repeat(depth), item.to_token_stream())
}

/// prettyplease's text of `item`, printed inside `depth` modules and those modules' lines taken
/// off; `None` when prettyplease panics, when the text does not parse back, or when what it parses
/// back to differs from `item`: in any token for an item a derive outside std's built-ins can read,
/// and otherwise in more than the punctuation prettyplease lays out.
pub(crate) fn pretty(item: &Item, depth: usize) -> Option<String> {
  let (text, back) = reprint(item, depth)?;
  let faithful = if derived(item) {
    same(back.to_token_stream(), item.to_token_stream())
  } else {
    same(unlaid(&back), unlaid(item))
  };
  if !faithful {
    return None;
  }

  // The modules' lines off: an opening line at each depth before, and a closing one after.
  let mut start = 0;
  let mut end = text.len();
  for level in 0..depth {
    let open = format!("{}mod {WRAPPER} {{\n", INDENT.repeat(level));
    start += text
      .get(start..)?
      .starts_with(&open)
      .then_some(open.len())?;
    let close = format!("{}}}\n", INDENT.repeat(level));
    end -= text.get(..end)?.ends_with(&close).then_some(close.len())?;
  }
  text.get(start..end).map(str::to_owned)
}

/// Whether prettyplease may print `item` and its text parses back to `item` token for token: what
/// smear-codegen's own items do, since they carry the punctuation prettyplease writes.
#[cfg(test)]
pub(crate) fn round_trips_exactly(item: &Item) -> bool {
  printable(item)
    && reprint(item, 0)
      .is_some_and(|(_, back)| same(back.to_token_stream(), item.to_token_stream()))
}

/// prettyplease's text of `item` printed inside `depth` modules, and the item it parses back to
/// inside them; `None` when prettyplease panics or the text does not parse back to one item in as
/// many modules.
fn reprint(item: &Item, depth: usize) -> Option<(String, Item)> {
  let mut wrapped = item.clone();
  for _ in 0..depth {
    wrapped = Item::Mod(wrapper(wrapped));
  }
  let file = syn::File {
    shebang: None,
    frontmatter: None,
    attrs: Vec::new(),
    items: vec![wrapped],
  };
  let text = panic::catch_unwind(AssertUnwindSafe(|| prettyplease::unparse(&file))).ok()?;

  // The text parses back to one item, inside the same modules.
  let back = syn::parse_file(&text).ok()?;
  let mut items = back.items;
  for _ in 0..depth {
    let [Item::Mod(module)] = <[Item; 1]>::try_from(items).ok()? else {
      return None;
    };
    if module.ident != WRAPPER {
      return None;
    }
    items = module.content?.1;
  }
  let [back] = <[Item; 1]>::try_from(items).ok()?;
  Some((text, back))
}

/// The module an item is printed inside: `mod __smear_codegen_print { item }`.
fn wrapper(item: Item) -> ItemMod {
  ItemMod {
    attrs: Vec::new(),
    vis: Visibility::Inherited,
    unsafety: None,
    mod_token: Default::default(),
    ident: Ident::new(WRAPPER, Span::call_site()),
    content: Some((Default::default(), vec![item])),
    semi: None,
  }
}

/// `item`'s tokens without the punctuation prettyplease lays out, as the module's docs list it.
fn unlaid(item: &Item) -> TokenStream {
  let mut copy = item.clone();
  Unlay.visit_item_mut(&mut copy);
  copy.to_token_stream()
}

/// The walk of [`unlaid`], which takes the punctuation prettyplease lays out off each node.
struct Unlay;

/// Each `visit_*_mut` that takes the trailing punctuation off the node's list, then walks it.
macro_rules! untrail {
  ($($visit:ident($node:ty) => $field:ident;)*) => {
    $(
      fn $visit(&mut self, node: &mut $node) {
        node.$field.pop_punct();
        visit_mut::$visit(self, node);
      }
    )*
  };
}

impl VisitMut for Unlay {
  untrail! {
    visit_fields_named_mut(FieldsNamed) => named;
    visit_fields_unnamed_mut(FieldsUnnamed) => unnamed;
    visit_expr_array_mut(ExprArray) => elems;
    visit_expr_call_mut(ExprCall) => args;
    visit_expr_closure_mut(ExprClosure) => inputs;
    visit_expr_tuple_mut(ExprTuple) => elems;
    visit_generics_mut(Generics) => params;
    visit_bound_lifetimes_mut(BoundLifetimes) => lifetimes;
    visit_precise_capture_mut(PreciseCapture) => params;
    visit_where_clause_mut(syn::WhereClause) => predicates;
    visit_lifetime_param_mut(LifetimeParam) => bounds;
    visit_type_param_mut(TypeParam) => bounds;
    visit_predicate_lifetime_mut(PredicateLifetime) => bounds;
    visit_predicate_type_mut(PredicateType) => bounds;
    visit_item_enum_mut(ItemEnum) => variants;
    visit_item_trait_mut(ItemTrait) => supertraits;
    visit_item_trait_alias_mut(ItemTraitAlias) => bounds;
    visit_trait_item_type_mut(TraitItemType) => bounds;
    visit_use_group_mut(UseGroup) => items;
    visit_signature_mut(Signature) => inputs;
    visit_pat_slice_mut(PatSlice) => elems;
    visit_pat_tuple_mut(PatTuple) => elems;
    visit_parenthesized_generic_arguments_mut(ParenthesizedGenericArguments) => inputs;
    visit_type_fn_ptr_mut(TypeFnPtr) => inputs;
    visit_type_impl_trait_mut(TypeImplTrait) => bounds;
    visit_type_trait_object_mut(TypeTraitObject) => bounds;
    visit_type_tuple_mut(TypeTuple) => elems;
  }

  fn visit_expr_method_call_mut(&mut self, node: &mut ExprMethodCall) {
    node.args.pop_punct();
    if node
      .turbofish
      .as_ref()
      .is_some_and(|turbofish| turbofish.args.is_empty())
    {
      node.turbofish = None;
    }
    visit_mut::visit_expr_method_call_mut(self, node);
  }

  fn visit_path_segment_mut(&mut self, node: &mut PathSegment) {
    let empty = matches!(
      &node.arguments,
      PathArguments::AngleBracketed(arguments) if arguments.args.is_empty()
    );
    if empty {
      node.arguments = PathArguments::None;
    }
    visit_mut::visit_path_segment_mut(self, node);
  }

  fn visit_angle_bracketed_generic_arguments_mut(
    &mut self,
    node: &mut AngleBracketedGenericArguments,
  ) {
    node.args.pop_punct();
    visit_mut::visit_angle_bracketed_generic_arguments_mut(self, node);
  }

  // prettyplease writes the `::` before generic arguments only where an expression or a pattern
  // needs it: not in a type, a bound, an impl's trait, the trait of a qualified path, or the
  // arguments of an associated type, constant or constraint.

  fn visit_type_path_mut(&mut self, node: &mut TypePath) {
    untype(&mut node.path, usize::MAX);
    visit_mut::visit_type_path_mut(self, node);
  }

  fn visit_trait_bound_mut(&mut self, node: &mut TraitBound) {
    untype(&mut node.path, usize::MAX);
    visit_mut::visit_trait_bound_mut(self, node);
  }

  fn visit_item_impl_mut(&mut self, node: &mut ItemImpl) {
    if let Some((path, _)) = &mut node.trait_ {
      untype(path, usize::MAX);
    }
    visit_mut::visit_item_impl_mut(self, node);
  }

  fn visit_expr_path_mut(&mut self, node: &mut ExprPath) {
    untype(&mut node.path, qualified(node.qself.as_ref()));
    visit_mut::visit_expr_path_mut(self, node);
  }

  fn visit_expr_struct_mut(&mut self, node: &mut ExprStruct) {
    node.fields.pop_punct();
    untype(&mut node.path, qualified(node.qself.as_ref()));
    visit_mut::visit_expr_struct_mut(self, node);
  }

  fn visit_pat_struct_mut(&mut self, node: &mut PatStruct) {
    node.fields.pop_punct();
    untype(&mut node.path, qualified(node.qself.as_ref()));
    visit_mut::visit_pat_struct_mut(self, node);
  }

  fn visit_pat_tuple_struct_mut(&mut self, node: &mut PatTupleStruct) {
    node.elems.pop_punct();
    untype(&mut node.path, qualified(node.qself.as_ref()));
    visit_mut::visit_pat_tuple_struct_mut(self, node);
  }

  fn visit_assoc_type_mut(&mut self, node: &mut AssocType) {
    if let Some(generics) = &mut node.generics {
      generics.colon2_token = None;
    }
    visit_mut::visit_assoc_type_mut(self, node);
  }

  fn visit_assoc_const_mut(&mut self, node: &mut AssocConst) {
    if let Some(generics) = &mut node.generics {
      generics.colon2_token = None;
    }
    visit_mut::visit_assoc_const_mut(self, node);
  }

  fn visit_constraint_mut(&mut self, node: &mut Constraint) {
    node.bounds.pop_punct();
    if let Some(generics) = &mut node.generics {
      generics.colon2_token = None;
    }
    visit_mut::visit_constraint_mut(self, node);
  }

  // A string literal's spelling: a doc comment's text comes back escaped, whatever its attribute
  // held, so each is compared by its value, rewritten in one spelling. A suffix is kept as written.

  fn visit_lit_str_mut(&mut self, node: &mut LitStr) {
    if node.suffix().is_empty() {
      *node = LitStr::new(&node.value(), node.span());
    }
  }

  fn visit_lit_byte_str_mut(&mut self, node: &mut LitByteStr) {
    if node.suffix().is_empty() {
      *node = LitByteStr::new(&node.value(), node.span());
    }
  }

  fn visit_lit_cstr_mut(&mut self, node: &mut LitCStr) {
    if node.suffix().is_empty() {
      *node = LitCStr::new(&node.value(), node.span());
    }
  }

  fn visit_arm_mut(&mut self, node: &mut Arm) {
    node.comma = None;
    visit_mut::visit_arm_mut(self, node);
  }

  fn visit_pat_or_mut(&mut self, node: &mut PatOr) {
    node.leading_vert = None;
    visit_mut::visit_pat_or_mut(self, node);
  }
}

/// `path` with the `::` before the generic arguments of its first `count` segments taken off.
fn untype(path: &mut Path, count: usize) {
  for segment in path.segments.iter_mut().take(count) {
    if let PathArguments::AngleBracketed(arguments) = &mut segment.arguments {
      arguments.colon2_token = None;
    }
  }
}

/// How many segments of a path whose qualified self is `qself` name its trait: none without one.
fn qualified(qself: Option<&QSelf>) -> usize {
  qself.map_or(0, |qself| qself.position)
}

/// Whether two token streams hold the same tokens: identifiers by their spelling, punctuation by
/// its character and spacing, literals by their text, and groups by their delimiter and
/// their tokens, compared with an explicit stack, so that no depth of nesting deepens the call
/// stack.
fn same(left: TokenStream, right: TokenStream) -> bool {
  let mut stack = vec![(left.into_iter(), right.into_iter())];
  while let Some((mut left, mut right)) = stack.pop() {
    loop {
      match (left.next(), right.next()) {
        (None, None) => break,
        (Some(TokenTree::Group(one)), Some(TokenTree::Group(other))) => {
          if one.delimiter() != other.delimiter() {
            return false;
          }
          stack.push((left, right));
          stack.push((one.stream().into_iter(), other.stream().into_iter()));
          break;
        }
        (Some(TokenTree::Ident(one)), Some(TokenTree::Ident(other))) if one == other => {}
        (Some(TokenTree::Punct(one)), Some(TokenTree::Punct(other)))
          if one.as_char() == other.as_char() && one.spacing() == other.spacing() => {}
        (Some(TokenTree::Literal(one)), Some(TokenTree::Literal(other)))
          if one.to_string() == other.to_string() => {}
        _ => return false,
      }
    }
  }
  true
}

/// The attributes prettyplease may print: built-ins syn models as typed syntax, each written
/// as itself whatever the item. `cfg_attr`, a tool's attribute, and an attribute macro are none of
/// them.
pub(crate) const TYPED_ATTRIBUTES: [&str; 13] = [
  "doc",
  "derive",
  "allow",
  "warn",
  "deny",
  "forbid",
  "expect",
  "cfg",
  "inline",
  "must_use",
  "repr",
  "non_exhaustive",
  "deprecated",
];

/// The derives of std's built-in traits, which read no token of the item they derive for but its
/// shape.
const STD_DERIVES: [&str; 9] = [
  "Debug",
  "Clone",
  "Copy",
  "PartialEq",
  "Eq",
  "PartialOrd",
  "Ord",
  "Hash",
  "Default",
];

/// Whether prettyplease may print `item`, as the module's docs say: a walk of its tree finds no
/// macro invocation, no node syn keeps as tokens, no group with no delimiter, and no attribute but
/// [`TYPED_ATTRIBUTES`].
fn printable(item: &Item) -> bool {
  let mut walk = Printable(true);
  walk.visit_item(item);
  walk.0
}

/// The walk of [`printable`]: `false` once it finds what prettyplease may not print.
struct Printable(bool);

impl<'ast> Visit<'ast> for Printable {
  fn visit_macro(&mut self, _: &'ast Macro) {
    self.0 = false;
  }

  fn visit_attribute(&mut self, node: &'ast Attribute) {
    if !TYPED_ATTRIBUTES
      .iter()
      .any(|name| node.path().is_ident(name))
    {
      self.0 = false;
    }
    syn::visit::visit_attribute(self, node);
  }

  fn visit_item(&mut self, node: &'ast Item) {
    self.0 &= !matches!(node, Item::Verbatim(_));
    syn::visit::visit_item(self, node);
  }

  fn visit_foreign_item(&mut self, node: &'ast ForeignItem) {
    self.0 &= !matches!(node, ForeignItem::Verbatim(_));
    syn::visit::visit_foreign_item(self, node);
  }

  fn visit_trait_item(&mut self, node: &'ast TraitItem) {
    self.0 &= !matches!(node, TraitItem::Verbatim(_));
    syn::visit::visit_trait_item(self, node);
  }

  fn visit_impl_item(&mut self, node: &'ast ImplItem) {
    self.0 &= !matches!(node, ImplItem::Verbatim(_));
    syn::visit::visit_impl_item(self, node);
  }

  fn visit_expr(&mut self, node: &'ast Expr) {
    self.0 &= !matches!(node, Expr::Verbatim(_) | Expr::Group(_));
    syn::visit::visit_expr(self, node);
  }

  fn visit_pat(&mut self, node: &'ast Pat) {
    self.0 &= !matches!(node, Pat::Verbatim(_));
    syn::visit::visit_pat(self, node);
  }

  fn visit_type(&mut self, node: &'ast Type) {
    self.0 &= !matches!(node, Type::Verbatim(_) | Type::Group(_));
    syn::visit::visit_type(self, node);
  }

  fn visit_type_param_bound(&mut self, node: &'ast TypeParamBound) {
    self.0 &= !matches!(node, TypeParamBound::Verbatim(_));
    syn::visit::visit_type_param_bound(self, node);
  }

  fn visit_lit(&mut self, node: &'ast Lit) {
    self.0 &= !matches!(node, Lit::Verbatim(_));
    syn::visit::visit_lit(self, node);
  }
}

/// Whether a derive outside std's built-ins can read `item`: a `derive` anywhere in it names one,
/// or names what does not parse as paths. Such an item round-trips exactly, or is written as it is.
fn derived(item: &Item) -> bool {
  let mut walk = Derived(false);
  walk.visit_item(item);
  walk.0
}

/// The walk of [`derived`].
struct Derived(bool);

impl<'ast> Visit<'ast> for Derived {
  fn visit_attribute(&mut self, node: &'ast Attribute) {
    if node.path().is_ident("derive") {
      let paths = node.parse_args_with(Punctuated::<Path, Token![,]>::parse_terminated);
      self.0 |= !paths.is_ok_and(|paths| paths.iter().all(std_derive));
    }
  }
}

/// Whether `path` names a derive of std's built-in traits: one of [`STD_DERIVES`], written bare or
/// through `core`, `alloc` or `std`.
fn std_derive(path: &Path) -> bool {
  let mut segments = path.segments.iter();
  let (Some(first), Some(last)) = (segments.next(), path.segments.last()) else {
    return false;
  };
  let named = STD_DERIVES.iter().any(|name| last.ident == name)
    && path
      .segments
      .iter()
      .all(|segment| segment.arguments.is_none());
  let bare = path.leading_colon.is_none() && path.segments.len() == 1;
  let rooted = ["core", "alloc", "std"]
    .iter()
    .any(|root| first.ident == root);
  named && (bare || rooted)
}

#[cfg(test)]
mod tests;
