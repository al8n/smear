//! The one printing boundary every item crosses: a hook's, vitrina's and the base's own, each of
//! which can carry a schema's Rust syntax, through `@rust` and `@extern` strings among others.
//!
//! An item is printed by prettyplease when that is safe and faithful, and otherwise kept as
//! written, its tokens unformatted, so that valid input is never refused for its formatting:
//!
//! - an item that holds a `Verbatim` node anywhere, which syn keeps as tokens for syntax it does
//!   not model, is kept as written, since prettyplease reads such tokens again and panics on some;
//! - any other is printed by prettyplease, with its panic caught, and the text is parsed back and
//!   its tokens compared with the item's, but for what prettyplease lays out where the grammar of a
//!   typed node makes it mean nothing: the trailing `,` or `+` of a list, which it writes where it
//!   breaks the list over lines and leaves out where it does not, the `,` after a match arm, an
//!   or-pattern's leading `|`, the `::` before the generic arguments of a path in a type, a bound
//!   or an impl's trait, an empty `<>`, and the spelling of a string literal, which a doc comment's
//!   text changes. syn writes back the `,` a one-element tuple needs, so a tuple that lost it is
//!   still a difference. A macro's tokens and an attribute's are compared exactly: what they mean
//!   is the macro's, whose name may be another's;
//! - a panic, a text that does not parse back, or tokens that differ keep the item as written. A
//!   `macro_rules!` whose rules prettyplease cannot read, or a `thread_local!` whose last
//!   declaration prettyplease drops for want of a `;`, is so kept, and so is a doc comment whose
//!   trailing spaces it trims.
//!
//! An item is printed at the depth it stands at, inside as many modules, so that prettyplease
//! indents it, a literal's lines and a comment's untouched. Printing recurses once for each of
//! those modules, so an item deeper than [`MAX_DEPTH`], which smear's default limits never place,
//! is kept as written. An item kept as written is one line of tokens, which a literal of more lines
//! continues.
//!
//! The default panic hook writes a caught panic's message to stderr before the fallback runs, and a
//! build that sets `panic = "abort"` loses the fallback with the process.

use std::{
  mem,
  panic::{self, AssertUnwindSafe},
};

use proc_macro2::{Delimiter, Span, TokenStream, TokenTree};
use quote::ToTokens;
use smear_compiler::graphqlx::Limits;
use syn::{
  AngleBracketedGenericArguments, Arm, AssocConst, AssocType, BoundLifetimes, Constraint, Expr,
  ExprArray, ExprCall, ExprClosure, ExprMethodCall, ExprParen, ExprPath, ExprStruct, ExprTuple,
  FieldsNamed, FieldsUnnamed, ForeignItem, Generics, Ident, ImplItem, Item, ItemEnum, ItemImpl,
  ItemMod, ItemTrait, ItemTraitAlias, LifetimeParam, Lit, LitByteStr, LitCStr, LitStr,
  ParenthesizedGenericArguments, Pat, PatOr, PatSlice, PatStruct, PatTuple, PatTupleStruct, Path,
  PathArguments, PathSegment, PreciseCapture, PredicateLifetime, PredicateType, QSelf, Signature,
  TraitBound, TraitItem, TraitItemType, Type, TypeFnPtr, TypeImplTrait, TypeParam, TypeParamBound,
  TypeParen, TypePath, TypeTraitObject, TypeTuple, UseGroup, Visibility,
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

/// Makes `item` writable as source, before it is printed and whatever prints it: each group with no
/// delimiter syn holds as a node, an expression's or a type's, which a macro's `$e:expr` leaves,
/// becomes explicit parentheses, which read the same. `false` when such a group is left among
/// tokens syn keeps as written, a macro's or another's: no source spells it, and the text would
/// read its tokens as ungrouped.
pub(crate) fn materialize(item: &mut Item) -> bool {
  Materialize.visit_item_mut(item);
  !holds_invisible(item.to_token_stream())
}

/// The walk of [`materialize`].
struct Materialize;

impl VisitMut for Materialize {
  fn visit_expr_mut(&mut self, node: &mut Expr) {
    if matches!(node, Expr::Group(_))
      && let Expr::Group(group) = mem::replace(node, Expr::Verbatim(TokenStream::new()))
    {
      *node = Expr::Paren(ExprParen {
        attrs: group.attrs,
        paren_token: Default::default(),
        expr: group.expr,
      });
    }
    visit_mut::visit_expr_mut(self, node);
  }

  fn visit_type_mut(&mut self, node: &mut Type) {
    if matches!(node, Type::Group(_))
      && let Type::Group(group) = mem::replace(node, Type::Verbatim(TokenStream::new()))
    {
      *node = Type::Paren(TypeParen {
        attrs: group.attrs,
        paren_token: Default::default(),
        elem: group.elem,
      });
    }
    visit_mut::visit_type_mut(self, node);
  }
}

/// Whether `tokens` hold a group with no delimiter, at any depth, found with an explicit stack.
fn holds_invisible(tokens: TokenStream) -> bool {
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
    && !holds_verbatim(item)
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
/// back to differs from `item` in more than the punctuation prettyplease lays out.
pub(crate) fn pretty(item: &Item, depth: usize) -> Option<String> {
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

  // The text parses back to the same item, inside the same modules.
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
  let [inner] = <[Item; 1]>::try_from(items).ok()?;
  if !same(unlaid(&inner), unlaid(item)) {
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

/// Whether `item` holds a `Verbatim` node anywhere syn's walk reaches: an item, a foreign, trait or
/// impl item, an expression, a pattern, a type, a bound or a literal syn keeps as tokens.
fn holds_verbatim(item: &Item) -> bool {
  let mut found = Verbatim(false);
  found.visit_item(item);
  found.0
}

/// The walk of [`holds_verbatim`].
struct Verbatim(bool);

impl<'ast> Visit<'ast> for Verbatim {
  fn visit_item(&mut self, node: &'ast Item) {
    self.0 |= matches!(node, Item::Verbatim(_));
    syn::visit::visit_item(self, node);
  }

  fn visit_foreign_item(&mut self, node: &'ast ForeignItem) {
    self.0 |= matches!(node, ForeignItem::Verbatim(_));
    syn::visit::visit_foreign_item(self, node);
  }

  fn visit_trait_item(&mut self, node: &'ast TraitItem) {
    self.0 |= matches!(node, TraitItem::Verbatim(_));
    syn::visit::visit_trait_item(self, node);
  }

  fn visit_impl_item(&mut self, node: &'ast ImplItem) {
    self.0 |= matches!(node, ImplItem::Verbatim(_));
    syn::visit::visit_impl_item(self, node);
  }

  fn visit_expr(&mut self, node: &'ast syn::Expr) {
    self.0 |= matches!(node, syn::Expr::Verbatim(_));
    syn::visit::visit_expr(self, node);
  }

  fn visit_pat(&mut self, node: &'ast Pat) {
    self.0 |= matches!(node, Pat::Verbatim(_));
    syn::visit::visit_pat(self, node);
  }

  fn visit_type(&mut self, node: &'ast Type) {
    self.0 |= matches!(node, Type::Verbatim(_));
    syn::visit::visit_type(self, node);
  }

  fn visit_type_param_bound(&mut self, node: &'ast TypeParamBound) {
    self.0 |= matches!(node, TypeParamBound::Verbatim(_));
    syn::visit::visit_type_param_bound(self, node);
  }

  fn visit_lit(&mut self, node: &'ast Lit) {
    self.0 |= matches!(node, Lit::Verbatim(_));
    syn::visit::visit_lit(self, node);
  }
}

#[cfg(test)]
mod tests;
