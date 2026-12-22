//! Enforces `graphql-proto`'s `hold` soundness boundary (§8.4.2 rule 4 and §8.4.3's module rules).
//!
//! # Why a census rather than a comment
//!
//! `Owned::load` rests on two premises that the borrow checker cannot prove on its own across a
//! generic executor:
//!
//! - **P2** — the loading holder is the storing holder — rests on field privacy in
//!   `execute/split.rs` and `request/mod.rs`, plus three structural rules over `execute/`,
//!   `collect/` and `request/`:
//!   - **(i) one of each in reach**: at most one parameter (receiver included) mentioning
//!     `Executor`, `ExecState` or a lend, and at most one holder parameter; no helper returning a
//!     `Stored` or `StoredPtr`; no `static`, `thread_local!` or non-allowlisted struct/enum field
//!     carrying one; no callback parameter whose signature mentions one.
//!   - **(ii) seal confinement**: `Token` and `TOKEN` are named only in `hold.rs`, `execute/`,
//!     `collect/` and `request/`, and no `pub` item anywhere in the crate returns a `Token`,
//!     publishes a `Token` constant/static, or passes one to a caller's closure.
//!   - **(iii) state-field takes**: `mem::take`, `mem::replace` or `mem::swap` on an `ExecState`
//!     field is admitted only when the taken value is written back to the same field on every path
//!     within the same function (covering `expand`'s two scratch takes).
//! - **P4 and the text premise** rest on four rules over `hold.rs` and the crate:
//!   - `as_ref` on the source is called at exactly one site in `hold.rs`, inside `capture` (apart
//!     from `NonNull::as_ref` on `stored.ptr` inside `load`);
//!   - `hold.rs` never names `get_mut`, `make_mut`, `try_unwrap`, `into_inner` or
//!     `get_mut_unchecked`;
//!   - no `from_utf8_unchecked` (or `from_utf8_unchecked_mut`) appears in non-test crate sources
//!     outside `hold/plants.rs`;
//!   - `hold.rs` hands out no `&mut` from any function or method.
//!
//! `--selftest` runs every plant of §8.4.7 (f) against synthetic trees and requires each to fire on
//! its named rule, alongside a positive control and the real-tree check.

use std::{
  collections::{BTreeMap, BTreeSet},
  fs,
  path::{Path, PathBuf},
};

use proc_macro2::{TokenStream, TokenTree};
use syn::{
  Attribute, Block, Expr, FnArg, GenericArgument, GenericParam, Generics, ImplItem, Item, Meta,
  Pat, PathArguments, ReturnType, Signature, Stmt, TraitItem, Type, TypeParamBound, UseTree,
  Visibility, WherePredicate, spanned::Spanned as _, visit::Visit,
};

const STATE_OR_LEND: &[&str] = &[
  "Executor",
  "ExecState",
  "FieldRequest",
  "SourceField",
  "Merged",
  "Arguments",
  "ArgumentRef",
  "ArgumentSourceRef",
  "NamedVariableRef",
];

const STORED_NAMES: &[&str] = &["Stored", "StoredPtr"];

const HOLDER_CONCRETE: &[&str] = &["Borrowed", "Owned"];

const FORBIDDEN_ARC_MUT: &[&str] = &[
  "get_mut",
  "make_mut",
  "try_unwrap",
  "into_inner",
  "get_mut_unchecked",
];

/// Internal storage and lend types permitted to keep `Stored`, `StoredPtr`, or holder references.
///
/// Keyed by `(relative_path_under_graphql_proto_src, type_name)` so an identically named type in
/// another file is never silently acquitted.
const ALLOWED_STORAGE_TYPES: &[(&str, &str)] = &[
  ("execute/split.rs", "Executor"),
  ("execute/split.rs", "ExecState"),
  ("execute/mod.rs", "Meta"),
  ("execute/mod.rs", "Phase"),
  ("execute/mod.rs", "Subscribing"),
  ("collect/mod.rs", "Fragments"),
  ("collect/mod.rs", "Scratch"),
  ("collect/mod.rs", "Grouped"),
  ("collect/mod.rs", "Descent"),
  ("collect/mod.rs", "Walking"),
  ("collect/table.rs", "Table"),
  ("collect/table.rs", "Paid"),
  ("request/mod.rs", "NamedVariable"),
  ("request/mod.rs", "ArgumentSource"),
  ("request/mod.rs", "Argument"),
  ("request/mod.rs", "ArgumentSourceRef"),
  ("request/mod.rs", "ArgumentRef"),
  ("request/mod.rs", "Arguments"),
  ("request/mod.rs", "Merged"),
  ("request/mod.rs", "FieldRequest"),
  ("request/mod.rs", "SourceField"),
];

/// One violation of §8.4.2 rule 4 or §8.4.3's module rules.
#[derive(Debug, Clone)]
pub struct Finding {
  pub rule: &'static str,
  pub location: String,
  pub detail: String,
}

/// What one run of the `hold` census read and decided.
#[derive(Debug, Default)]
pub struct Report {
  pub files_read: usize,
  pub fns_checked: usize,
  pub takes_verified: usize,
  pub capture_as_ref_sites: usize,
  pub parse_errors: Vec<String>,
  pub findings: Vec<Finding>,
}

/// Scans `graphql-proto/src` under `repository`.
pub fn detect(repository: &Path) -> Report {
  detect_in(&repository.join("graphql-proto").join("src"))
}

/// Scans an arbitrary `src/` root, used directly by [`selftest`].
pub fn detect_in(src_root: &Path) -> Report {
  let mut report = Report::default();
  let mut files = Vec::new();
  if let Err(err) = collect_rs_files(src_root, src_root, &mut files) {
    report
      .parse_errors
      .push(format!("{}: {err}", src_root.display()));
    return report;
  }
  files.sort();

  for (rel, full) in files {
    if is_skipped_path(&rel) {
      continue;
    }
    let text = match fs::read_to_string(&full) {
      Ok(text) => text,
      Err(err) => {
        report.parse_errors.push(format!("{rel}: {err}"));
        continue;
      }
    };
    let parsed = match syn::parse_file(&text) {
      Ok(file) => file,
      Err(err) => {
        report.parse_errors.push(format!("{rel}: {err}"));
        continue;
      }
    };
    report.files_read += 1;
    check_file(&rel, &parsed, &mut report);
  }

  report
}

pub fn render(report: &Report, verbose: bool) {
  println!();
  println!(
    "── Hold soundness census ───────────────────────────────────────────────────────────────────"
  );
  println!(
    "read: {} files, {} functions in execute/collect/request, {} state-field takes verified, \
     {} capture `as_ref` site(s)",
    report.files_read, report.fns_checked, report.takes_verified, report.capture_as_ref_sites,
  );
  if report.parse_errors.is_empty() && report.findings.is_empty() {
    if verbose {
      println!("  no findings");
    }
  } else {
    for err in &report.parse_errors {
      println!("  x [PARSE] {err}");
    }
    for finding in &report.findings {
      println!(
        "  x [{}] {} — {}",
        finding.rule, finding.location, finding.detail
      );
    }
  }
  println!(
    "────────────────────────────────────────────────────────────────────────────────────────────"
  );
  println!();
}

pub fn verdict(report: &Report) -> bool {
  let mut ok = true;
  if !report.parse_errors.is_empty() {
    for err in &report.parse_errors {
      crate::error(&format!("hold census could not parse {err}"));
    }
    ok = false;
  }
  if report.files_read < 5 || report.fns_checked == 0 {
    crate::error(&format!(
      "hold census read only {} files and {} functions — the reader stopped finding \
       `graphql-proto/src`",
      report.files_read, report.fns_checked
    ));
    ok = false;
  }
  if report.takes_verified < 2 {
    crate::error(&format!(
      "hold census verified only {} `ExecState` take(s), expected at least `expand`'s 2",
      report.takes_verified
    ));
    ok = false;
  }
  if report.capture_as_ref_sites != 1 {
    crate::error(&format!(
      "hold census found {} source `as_ref` site(s) in `hold.rs::capture`, expected exactly 1",
      report.capture_as_ref_sites
    ));
    ok = false;
  }
  if !report.findings.is_empty() {
    crate::error(&format!(
      "hold census reported {} violation(s)",
      report.findings.len()
    ));
    for finding in &report.findings {
      println!(
        "  - [{}] {} — {}",
        finding.rule, finding.location, finding.detail
      );
    }
    ok = false;
  }
  if ok {
    println!(
      "hold-census OK: {} files, {} functions checked, {} state-field takes verified, {} capture \
       `as_ref` site",
      report.files_read, report.fns_checked, report.takes_verified, report.capture_as_ref_sites,
    );
  }
  ok
}

pub(crate) fn collect_rs_files(
  root: &Path,
  dir: &Path,
  out: &mut Vec<(String, PathBuf)>,
) -> std::io::Result<()> {
  for entry in fs::read_dir(dir)? {
    let entry = entry?;
    let path = entry.path();
    let file_type = entry.file_type()?;
    if file_type.is_dir() {
      collect_rs_files(root, &path, out)?;
    } else if file_type.is_file() && path.extension().and_then(|s| s.to_str()) == Some("rs") {
      let rel = path
        .strip_prefix(root)
        .unwrap_or(&path)
        .to_string_lossy()
        .replace('\\', "/");
      out.push((rel, path));
    }
  }
  Ok(())
}

fn is_skipped_path(rel: &str) -> bool {
  rel == "hold/plants.rs"
    || rel == "tests.rs"
    || rel.ends_with("/tests.rs")
    || rel.contains("/tests/")
    || rel.starts_with("tests/")
}

pub(crate) fn is_cfg_test(attrs: &[Attribute]) -> bool {
  for attr in attrs {
    if attr.path().is_ident("test") {
      return true;
    }
    if attr.path().is_ident("cfg")
      && let Ok(meta) = attr.parse_args::<Meta>()
      && meta_requires_test(&meta)
    {
      return true;
    }
  }
  false
}

fn meta_requires_test(meta: &Meta) -> bool {
  match meta {
    Meta::Path(path) => path.is_ident("test"),
    Meta::List(list) if list.path.is_ident("all") => {
      let parsed =
        list.parse_args_with(syn::punctuated::Punctuated::<Meta, syn::Token![,]>::parse_terminated);
      parsed.is_ok_and(|items| items.iter().any(meta_requires_test))
    }
    _ => false,
  }
}

fn in_checked_family(rel: &str) -> bool {
  rel == "execute.rs"
    || rel.starts_with("execute/")
    || rel == "collect.rs"
    || rel.starts_with("collect/")
    || rel == "request.rs"
    || rel.starts_with("request/")
}

fn is_hold_rs(rel: &str) -> bool {
  rel == "hold.rs"
}

fn in_token_allowed(rel: &str) -> bool {
  is_hold_rs(rel) || in_checked_family(rel)
}

fn check_file(rel: &str, file: &syn::File, report: &mut Report) {
  let ctx = FileCtx {
    rel,
    in_family: in_checked_family(rel),
    is_hold: is_hold_rs(rel),
    token_allowed: in_token_allowed(rel),
  };
  check_items(&ctx, &file.items, report);
}

struct FileCtx<'a> {
  rel: &'a str,
  in_family: bool,
  is_hold: bool,
  token_allowed: bool,
}

impl FileCtx<'_> {
  fn loc(&self, line: usize) -> String {
    format!("{}:{line}", self.rel)
  }
}

fn check_items(ctx: &FileCtx<'_>, items: &[Item], report: &mut Report) {
  for item in items {
    if is_cfg_test(item_attrs(item)) {
      continue;
    }
    match item {
      Item::Mod(item_mod) => {
        if let Some((_, inner)) = &item_mod.content {
          check_items(ctx, inner, report);
        }
      }
      Item::Use(item_use) => {
        check_use_tree(ctx, &item_use.tree, report);
      }
      Item::Static(item_static) => {
        check_static_item(ctx, item_static, report);
      }
      Item::Const(item_const) => {
        if matches!(item_const.vis, Visibility::Public(_))
          && type_mentions_ident(&item_const.ty, "Token")
        {
          report.findings.push(Finding {
            rule: "rule(ii)/pub-token",
            location: ctx.loc(item_const.ident.span().start().line),
            detail: format!("`pub const {}` exposes `Token`", item_const.ident),
          });
        }
        scan_expr_general(ctx, &item_const.expr, None, report);
      }
      Item::Struct(item_struct) => {
        if ctx.in_family {
          check_adt_fields(
            ctx,
            &item_struct.ident.to_string(),
            &item_struct.generics,
            &item_struct.fields,
            report,
          );
        }
        if !ctx.token_allowed {
          scan_tokens_for_forbidden_token(ctx, &item_struct.fields, report);
        }
      }
      Item::Enum(item_enum) => {
        if ctx.in_family {
          let enum_name = item_enum.ident.to_string();
          for variant in &item_enum.variants {
            check_adt_fields(
              ctx,
              &enum_name,
              &item_enum.generics,
              &variant.fields,
              report,
            );
          }
        }
        if !ctx.token_allowed {
          for variant in &item_enum.variants {
            scan_tokens_for_forbidden_token(ctx, &variant.fields, report);
          }
        }
      }
      Item::Type(item_type) => {
        if matches!(item_type.vis, Visibility::Public(_))
          && type_mentions_ident(&item_type.ty, "Token")
        {
          report.findings.push(Finding {
            rule: "rule(ii)/pub-token",
            location: ctx.loc(item_type.ident.span().start().line),
            detail: format!("`pub type {}` exposes `Token`", item_type.ident),
          });
        }
        if !ctx.token_allowed && type_mentions_ident(&item_type.ty, "Token") {
          report.findings.push(Finding {
            rule: "rule(ii)/token-module",
            location: ctx.loc(item_type.ident.span().start().line),
            detail: format!(
              "`type {}` names `Token` outside allowed modules",
              item_type.ident
            ),
          });
        }
      }
      Item::Fn(item_fn) => {
        check_function(
          ctx,
          &item_fn.vis,
          &item_fn.sig,
          Some(&item_fn.block),
          None,
          None,
          report,
        );
      }
      Item::Impl(item_impl) => {
        let impl_self = SelfKind::classify(&item_impl.self_ty, &item_impl.generics);
        for impl_item in &item_impl.items {
          if is_cfg_test(impl_item_attrs(impl_item)) {
            continue;
          }
          match impl_item {
            ImplItem::Fn(method) => {
              check_function(
                ctx,
                &method.vis,
                &method.sig,
                Some(&method.block),
                Some(&item_impl.generics),
                Some(impl_self),
                report,
              );
            }
            ImplItem::Const(item_const) => {
              if matches!(item_const.vis, Visibility::Public(_))
                && type_mentions_ident(&item_const.ty, "Token")
              {
                report.findings.push(Finding {
                  rule: "rule(ii)/pub-token",
                  location: ctx.loc(item_const.ident.span().start().line),
                  detail: format!("`pub const {}` exposes `Token`", item_const.ident),
                });
              }
              scan_expr_general(ctx, &item_const.expr, None, report);
            }
            ImplItem::Macro(mac) => {
              check_macro_tokens(ctx, &mac.mac.path, &mac.mac.tokens, report);
            }
            _ => {}
          }
        }
      }
      Item::Trait(item_trait) => {
        let trait_pub = matches!(item_trait.vis, Visibility::Public(_));
        for trait_item in &item_trait.items {
          if is_cfg_test(trait_item_attrs(trait_item)) {
            continue;
          }
          if let TraitItem::Fn(method) = trait_item {
            let vis = if trait_pub {
              &item_trait.vis
            } else {
              &Visibility::Inherited
            };
            check_function(
              ctx,
              vis,
              &method.sig,
              method.default.as_ref(),
              Some(&item_trait.generics),
              None,
              report,
            );
          }
        }
      }
      Item::Macro(item_macro) => {
        check_macro_tokens(ctx, &item_macro.mac.path, &item_macro.mac.tokens, report);
      }
      _ => {}
    }
  }
}

pub(crate) fn item_attrs(item: &Item) -> &[Attribute] {
  match item {
    Item::Const(i) => &i.attrs,
    Item::Enum(i) => &i.attrs,
    Item::ExternCrate(i) => &i.attrs,
    Item::Fn(i) => &i.attrs,
    Item::ForeignMod(i) => &i.attrs,
    Item::Impl(i) => &i.attrs,
    Item::Macro(i) => &i.attrs,
    Item::Mod(i) => &i.attrs,
    Item::Static(i) => &i.attrs,
    Item::Struct(i) => &i.attrs,
    Item::Trait(i) => &i.attrs,
    Item::TraitAlias(i) => &i.attrs,
    Item::Type(i) => &i.attrs,
    Item::Union(i) => &i.attrs,
    Item::Use(i) => &i.attrs,
    _ => &[],
  }
}

pub(crate) fn impl_item_attrs(item: &ImplItem) -> &[Attribute] {
  match item {
    ImplItem::Const(i) => &i.attrs,
    ImplItem::Fn(i) => &i.attrs,
    ImplItem::Type(i) => &i.attrs,
    ImplItem::Macro(i) => &i.attrs,
    _ => &[],
  }
}

pub(crate) fn trait_item_attrs(item: &TraitItem) -> &[Attribute] {
  match item {
    TraitItem::Const(i) => &i.attrs,
    TraitItem::Fn(i) => &i.attrs,
    TraitItem::Type(i) => &i.attrs,
    TraitItem::Macro(i) => &i.attrs,
    _ => &[],
  }
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum SelfKind {
  None,
  StateOrLend { is_exec_state: bool },
  Holder,
}

impl SelfKind {
  fn classify(ty: &Type, generics: &Generics) -> Self {
    let holder_params = collect_holder_params(generics);
    if type_mentions_any(ty, STATE_OR_LEND) {
      Self::StateOrLend {
        is_exec_state: type_mentions_ident(ty, "ExecState"),
      }
    } else if count_direct_holders(ty, &holder_params, Self::None) > 0 {
      Self::Holder
    } else {
      Self::None
    }
  }
}

fn collect_holder_params(generics: &Generics) -> BTreeSet<String> {
  let mut out = BTreeSet::new();
  for param in &generics.params {
    if let GenericParam::Type(tp) = param
      && bounds_mention_any(&tp.bounds, &["Hold", "Raw"])
    {
      out.insert(tp.ident.to_string());
    }
  }
  if let Some(wc) = &generics.where_clause {
    for pred in &wc.predicates {
      if let WherePredicate::Type(tp) = pred
        && bounds_mention_any(&tp.bounds, &["Hold", "Raw"])
        && let Type::Path(p) = &tp.bounded_ty
        && p.qself.is_none()
        && let Some(ident) = p.path.get_ident()
      {
        out.insert(ident.to_string());
      }
    }
  }
  out
}

fn collect_fn_bounds(generics: &Generics, out: &mut BTreeMap<String, Vec<TypeParamBound>>) {
  for param in &generics.params {
    if let GenericParam::Type(tp) = param {
      let fn_bounds: Vec<TypeParamBound> = tp
        .bounds
        .iter()
        .filter(|b| bound_is_fn_trait(b))
        .cloned()
        .collect();
      if !fn_bounds.is_empty() {
        out
          .entry(tp.ident.to_string())
          .or_default()
          .extend(fn_bounds);
      }
    }
  }
  if let Some(wc) = &generics.where_clause {
    for pred in &wc.predicates {
      if let WherePredicate::Type(tp) = pred
        && let Type::Path(p) = &tp.bounded_ty
        && p.qself.is_none()
        && let Some(ident) = p.path.get_ident()
      {
        let fn_bounds: Vec<TypeParamBound> = tp
          .bounds
          .iter()
          .filter(|b| bound_is_fn_trait(b))
          .cloned()
          .collect();
        if !fn_bounds.is_empty() {
          out.entry(ident.to_string()).or_default().extend(fn_bounds);
        }
      }
    }
  }
}

fn bounds_mention_any(
  bounds: &syn::punctuated::Punctuated<TypeParamBound, syn::Token![+]>,
  names: &[&str],
) -> bool {
  bounds.iter().any(|b| match b {
    TypeParamBound::Trait(tb) => tb
      .path
      .segments
      .last()
      .is_some_and(|seg| names.iter().any(|n| seg.ident == n)),
    _ => false,
  })
}

fn bound_is_fn_trait(bound: &TypeParamBound) -> bool {
  match bound {
    TypeParamBound::Trait(tb) => tb
      .path
      .segments
      .last()
      .is_some_and(|seg| matches!(seg.ident.to_string().as_str(), "Fn" | "FnMut" | "FnOnce")),
    _ => false,
  }
}

fn check_use_tree(ctx: &FileCtx<'_>, tree: &UseTree, report: &mut Report) {
  match tree {
    UseTree::Path(p) => {
      check_use_ident(ctx, &p.ident, report);
      check_use_tree(ctx, &p.tree, report);
    }
    UseTree::Name(n) => check_use_ident(ctx, &n.ident, report),
    UseTree::Rename(r) => {
      check_use_ident(ctx, &r.ident, report);
      check_use_ident(ctx, &r.rename, report);
    }
    UseTree::Group(g) => {
      for inner in &g.items {
        check_use_tree(ctx, inner, report);
      }
    }
    UseTree::Glob(_) => {}
  }
}

fn check_use_ident(ctx: &FileCtx<'_>, ident: &syn::Ident, report: &mut Report) {
  let name = ident.to_string();
  let line = ident.span().start().line;
  if !ctx.token_allowed && (name == "Token" || name == "TOKEN") {
    report.findings.push(Finding {
      rule: "rule(ii)/token-module",
      location: ctx.loc(line),
      detail: format!("`{name}` imported outside `hold.rs`, `execute/`, `collect/` and `request/`"),
    });
  }
  if name == "from_utf8_unchecked" || name == "from_utf8_unchecked_mut" {
    report.findings.push(Finding {
      rule: "module/from-utf8-unchecked",
      location: ctx.loc(line),
      detail: format!("`{name}` is forbidden in crate sources"),
    });
  }
  if ctx.is_hold && FORBIDDEN_ARC_MUT.contains(&name.as_str()) {
    report.findings.push(Finding {
      rule: "module/arc-mut",
      location: ctx.loc(line),
      detail: format!("`{name}` is forbidden in `hold.rs`"),
    });
  }
}

fn check_static_item(ctx: &FileCtx<'_>, item: &syn::ItemStatic, report: &mut Report) {
  let line = item.ident.span().start().line;
  if matches!(item.vis, Visibility::Public(_)) && type_mentions_ident(&item.ty, "Token") {
    report.findings.push(Finding {
      rule: "rule(ii)/pub-token",
      location: ctx.loc(line),
      detail: format!("`pub static {}` exposes `Token`", item.ident),
    });
  }
  if type_mentions_any(&item.ty, STATE_OR_LEND)
    || type_mentions_any(&item.ty, STORED_NAMES)
    || type_mentions_any(&item.ty, HOLDER_CONCRETE)
  {
    report.findings.push(Finding {
      rule: "rule(i)/static",
      location: ctx.loc(line),
      detail: format!(
        "`static {}` outlives a call while naming an executor, lend, holder or `Stored`",
        item.ident
      ),
    });
  }
  if !ctx.token_allowed && type_mentions_ident(&item.ty, "Token") {
    report.findings.push(Finding {
      rule: "rule(ii)/token-module",
      location: ctx.loc(line),
      detail: format!(
        "`static {}` names `Token` outside allowed modules",
        item.ident
      ),
    });
  }
  scan_expr_general(ctx, &item.expr, None, report);
}

fn check_adt_fields(
  ctx: &FileCtx<'_>,
  type_name: &str,
  generics: &Generics,
  fields: &syn::Fields,
  report: &mut Report,
) {
  let allowed = ALLOWED_STORAGE_TYPES
    .iter()
    .any(|(file, name)| *file == ctx.rel && *name == type_name);
  if allowed {
    return;
  }
  let holder_params = collect_holder_params(generics);
  for field in fields.iter() {
    let mentions_forbidden = type_mentions_any(&field.ty, STATE_OR_LEND)
      || type_mentions_any(&field.ty, STORED_NAMES)
      || type_mentions_any(&field.ty, HOLDER_CONCRETE)
      || count_direct_holders(&field.ty, &holder_params, SelfKind::None) > 0;
    if mentions_forbidden {
      let line = field.ty.span().start().line;
      let field_label = field
        .ident
        .as_ref()
        .map_or_else(|| "tuple field".to_string(), |i| format!("field `{i}`"));
      report.findings.push(Finding {
        rule: "rule(i)/field",
        location: ctx.loc(line),
        detail: format!(
          "`{type_name}`'s {field_label} names an executor, lend, holder or `Stored` outside the \
           allowlisted storage types"
        ),
      });
    }
  }
}

fn check_function(
  ctx: &FileCtx<'_>,
  vis: &Visibility,
  sig: &Signature,
  body: Option<&Block>,
  impl_generics: Option<&Generics>,
  self_kind: Option<SelfKind>,
  report: &mut Report,
) {
  let fn_name = sig.ident.to_string();
  let fn_line = sig.ident.span().start().line;
  let self_kind = self_kind.unwrap_or(SelfKind::None);

  let mut holder_params = impl_generics.map(collect_holder_params).unwrap_or_default();
  holder_params.extend(collect_holder_params(&sig.generics));

  let mut fn_bounds = BTreeMap::new();
  if let Some(ig) = impl_generics {
    collect_fn_bounds(ig, &mut fn_bounds);
  }
  collect_fn_bounds(&sig.generics, &mut fn_bounds);

  // Rule (ii): no `pub` item returns `Token` or passes `Token` to a caller's closure.
  if matches!(vis, Visibility::Public(_)) {
    if let ReturnType::Type(_, ret_ty) = &sig.output
      && type_mentions_ident(ret_ty, "Token")
    {
      report.findings.push(Finding {
        rule: "rule(ii)/pub-token",
        location: ctx.loc(fn_line),
        detail: format!("`pub fn {fn_name}` returns a type mentioning `Token`"),
      });
    }
    for input in &sig.inputs {
      if let FnArg::Typed(pat_ty) = input
        && callback_mentions_ident(&pat_ty.ty, &fn_bounds, "Token")
      {
        report.findings.push(Finding {
          rule: "rule(ii)/pub-token",
          location: ctx.loc(pat_ty.ty.span().start().line),
          detail: format!("`pub fn {fn_name}` passes `Token` to a caller's callback"),
        });
      }
    }
  }

  // Rule (ii): `Token` outside allowed modules in signatures.
  if !ctx.token_allowed {
    scan_tokens_for_forbidden_token(ctx, sig, report);
  }

  // Module rule 4: `hold.rs` hands out no `&mut`.
  if ctx.is_hold
    && let ReturnType::Type(_, ret_ty) = &sig.output
    && type_contains_mut_ref(ret_ty)
  {
    report.findings.push(Finding {
      rule: "module/mut-out",
      location: ctx.loc(ret_ty.span().start().line),
      detail: format!("`hold.rs` function `{fn_name}` returns a `&mut` reference"),
    });
  }

  // Rule (i) and Rule (iii) inside `execute/`, `collect/` and `request/`.
  if ctx.in_family {
    report.fns_checked += 1;
    let mut state_or_lend_count = 0usize;
    let mut holder_count = 0usize;
    let mut exec_state_vars = BTreeSet::new();

    for input in &sig.inputs {
      match input {
        FnArg::Receiver(_) => match self_kind {
          SelfKind::StateOrLend { is_exec_state } => {
            state_or_lend_count += 1;
            if is_exec_state {
              exec_state_vars.insert("self".to_string());
            }
          }
          SelfKind::Holder => {
            holder_count += 1;
          }
          SelfKind::None => {}
        },
        FnArg::Typed(pat_ty) => {
          if callback_mentions_family(&pat_ty.ty, &fn_bounds, &holder_params, self_kind) {
            report.findings.push(Finding {
              rule: "rule(i)/callback",
              location: ctx.loc(pat_ty.ty.span().start().line),
              detail: format!(
                "`{fn_name}` takes a callback whose signature mentions an executor, state, lend, \
                 holder or `Stored`"
              ),
            });
          } else {
            state_or_lend_count += count_state_or_lend(&pat_ty.ty, self_kind);
            holder_count += count_direct_holders(&pat_ty.ty, &holder_params, self_kind);
          }

          let mentions_exec_state = type_mentions_ident(&pat_ty.ty, "ExecState")
            || (matches!(
              self_kind,
              SelfKind::StateOrLend {
                is_exec_state: true
              }
            ) && type_mentions_ident(&pat_ty.ty, "Self"));
          if mentions_exec_state && let Some(name) = pat_ident(&pat_ty.pat) {
            exec_state_vars.insert(name);
          }
        }
      }
    }

    if state_or_lend_count > 1 {
      report.findings.push(Finding {
        rule: "rule(i)/params",
        location: ctx.loc(fn_line),
        detail: format!(
          "`{fn_name}` brings {state_or_lend_count} `Executor`/`ExecState`/lend parameters into \
           reach (max 1)"
        ),
      });
    }
    if holder_count > 1 {
      report.findings.push(Finding {
        rule: "rule(i)/params",
        location: ctx.loc(fn_line),
        detail: format!("`{fn_name}` brings {holder_count} holder parameters into reach (max 1)"),
      });
    }

    if let ReturnType::Type(_, ret_ty) = &sig.output
      && type_mentions_any(ret_ty, STORED_NAMES)
    {
      report.findings.push(Finding {
        rule: "rule(i)/stored-return",
        location: ctx.loc(ret_ty.span().start().line),
        detail: format!(
          "`{fn_name}` returns a `Stored`/`StoredPtr`, which could be written into another executor"
        ),
      });
    }

    if let Some(block) = body
      && !exec_state_vars.is_empty()
    {
      check_exec_state_takes(ctx, &fn_name, block, &exec_state_vars, report);
    }
  }

  if let Some(block) = body {
    let fn_context = if ctx.is_hold {
      Some(fn_name.as_str())
    } else {
      None
    };
    scan_block_general(ctx, block, fn_context, report);
  }
}

fn pat_ident(pat: &Pat) -> Option<String> {
  match pat {
    Pat::Ident(pi) => Some(pi.ident.to_string()),
    Pat::Reference(pr) => pat_ident(&pr.pat),
    Pat::Type(pt) => pat_ident(&pt.pat),
    _ => None,
  }
}

fn count_state_or_lend(ty: &Type, self_kind: SelfKind) -> usize {
  match ty {
    Type::Reference(r) => count_state_or_lend(&r.elem, self_kind),
    Type::Ptr(p) => count_state_or_lend(&p.elem, self_kind),
    Type::Paren(p) => count_state_or_lend(&p.elem, self_kind),
    Type::Group(g) => count_state_or_lend(&g.elem, self_kind),
    Type::Tuple(t) => t
      .elems
      .iter()
      .map(|e| count_state_or_lend(e, self_kind))
      .sum(),
    Type::Slice(s) => {
      if count_state_or_lend(&s.elem, self_kind) > 0 {
        2
      } else {
        0
      }
    }
    Type::Array(a) => {
      if count_state_or_lend(&a.elem, self_kind) > 0 {
        2
      } else {
        0
      }
    }
    Type::Path(p) => {
      if p.qself.is_some() {
        return 0;
      }
      let Some(last) = p.path.segments.last() else {
        return 0;
      };
      let name = last.ident.to_string();
      if STATE_OR_LEND.contains(&name.as_str())
        || (name == "Self" && matches!(self_kind, SelfKind::StateOrLend { .. }))
      {
        return 1;
      }
      let is_multi_container = matches!(
        name.as_str(),
        "Vec" | "VecDeque" | "SmallVec" | "BTreeMap" | "HashMap" | "IndexMap"
      );
      let inner: usize = match &last.arguments {
        PathArguments::AngleBracketed(ab) => ab
          .args
          .iter()
          .map(|arg| match arg {
            GenericArgument::Type(inner_ty) => count_state_or_lend(inner_ty, self_kind),
            _ => 0,
          })
          .sum(),
        _ => 0,
      };
      if is_multi_container && inner > 0 {
        2
      } else {
        inner
      }
    }
    _ => 0,
  }
}

fn count_direct_holders(ty: &Type, holder_params: &BTreeSet<String>, self_kind: SelfKind) -> usize {
  match ty {
    Type::Reference(r) => count_direct_holders(&r.elem, holder_params, self_kind),
    Type::Ptr(p) => count_direct_holders(&p.elem, holder_params, self_kind),
    Type::Paren(p) => count_direct_holders(&p.elem, holder_params, self_kind),
    Type::Group(g) => count_direct_holders(&g.elem, holder_params, self_kind),
    Type::Tuple(t) => t
      .elems
      .iter()
      .map(|e| count_direct_holders(e, holder_params, self_kind))
      .sum(),
    Type::Slice(s) => {
      if count_direct_holders(&s.elem, holder_params, self_kind) > 0 {
        2
      } else {
        0
      }
    }
    Type::Array(a) => {
      if count_direct_holders(&a.elem, holder_params, self_kind) > 0 {
        2
      } else {
        0
      }
    }
    Type::ImplTrait(it) => {
      if bounds_mention_any(&it.bounds, &["Hold", "Raw"]) {
        1
      } else {
        0
      }
    }
    Type::TraitObject(to) => {
      if bounds_mention_any(&to.bounds, &["Hold", "Raw"]) {
        1
      } else {
        0
      }
    }
    Type::Path(p) => {
      if p.qself.is_some() {
        return 0;
      }
      if p.path.segments.len() == 1 {
        let name = p.path.segments[0].ident.to_string();
        if holder_params.contains(&name)
          || HOLDER_CONCRETE.contains(&name.as_str())
          || (name == "Self" && matches!(self_kind, SelfKind::Holder))
        {
          return 1;
        }
      } else if p.path.segments.len() == 2 {
        let first = p.path.segments[0].ident.to_string();
        let second = p.path.segments[1].ident.to_string();
        if holder_params.contains(&first) && second == "Lend" {
          return 1;
        }
      }
      let Some(last) = p.path.segments.last() else {
        return 0;
      };
      let last_name = last.ident.to_string();
      if HOLDER_CONCRETE.contains(&last_name.as_str()) {
        return 1;
      }
      // Do not descend into type arguments of `Executor`, `ExecState`, lends, or storage wrappers
      // (their `H` or `H::Store` argument names the holder type, not a separate holder value).
      if STATE_OR_LEND.contains(&last_name.as_str())
        || matches!(
          last_name.as_str(),
          "Fragments"
            | "Table"
            | "Paid"
            | "Scratch"
            | "Grouped"
            | "Descent"
            | "Walking"
            | "Meta"
            | "Phase"
            | "Subscribing"
            | "Argument"
            | "ArgumentSource"
            | "NamedVariable"
            | "OwnedRef"
            | "Store"
            | "Out"
            | "Stored"
            | "StoredPtr"
        )
      {
        return 0;
      }
      let is_multi_container = matches!(
        last_name.as_str(),
        "Vec" | "VecDeque" | "SmallVec" | "BTreeMap" | "HashMap" | "IndexMap"
      );
      let inner: usize = match &last.arguments {
        PathArguments::AngleBracketed(ab) => ab
          .args
          .iter()
          .map(|arg| match arg {
            GenericArgument::Type(inner_ty) => {
              count_direct_holders(inner_ty, holder_params, self_kind)
            }
            _ => 0,
          })
          .sum(),
        _ => 0,
      };
      if is_multi_container && inner > 0 {
        2
      } else {
        inner
      }
    }
    _ => 0,
  }
}

fn callback_mentions_family(
  ty: &Type,
  fn_bounds: &BTreeMap<String, Vec<TypeParamBound>>,
  holder_params: &BTreeSet<String>,
  self_kind: SelfKind,
) -> bool {
  let check_ty = |t: &Type| {
    type_mentions_any(t, STATE_OR_LEND)
      || type_mentions_any(t, STORED_NAMES)
      || type_mentions_any(t, HOLDER_CONCRETE)
      || count_direct_holders(t, holder_params, self_kind) > 0
      || (!matches!(self_kind, SelfKind::None) && type_mentions_ident(t, "Self"))
  };
  callback_check(ty, fn_bounds, &check_ty)
}

fn callback_mentions_ident(
  ty: &Type,
  fn_bounds: &BTreeMap<String, Vec<TypeParamBound>>,
  ident: &str,
) -> bool {
  callback_check(ty, fn_bounds, &|t| type_mentions_ident(t, ident))
}

fn callback_check(
  ty: &Type,
  fn_bounds: &BTreeMap<String, Vec<TypeParamBound>>,
  pred: &dyn Fn(&Type) -> bool,
) -> bool {
  match ty {
    Type::Reference(r) => callback_check(&r.elem, fn_bounds, pred),
    Type::Paren(p) => callback_check(&p.elem, fn_bounds, pred),
    Type::Group(g) => callback_check(&g.elem, fn_bounds, pred),
    Type::FnPtr(bf) => {
      bf.inputs.iter().any(|arg| pred(&arg.ty))
        || matches!(&bf.output, ReturnType::Type(_, out) if pred(out.as_ref()))
    }
    Type::ImplTrait(it) => it.bounds.iter().any(|b| fn_bound_matches(b, pred)),
    Type::TraitObject(to) => to.bounds.iter().any(|b| fn_bound_matches(b, pred)),
    Type::Path(p) => {
      if p.qself.is_none()
        && let Some(ident) = p.path.get_ident()
        && let Some(bounds) = fn_bounds.get(&ident.to_string())
      {
        return bounds.iter().any(|b| fn_bound_matches(b, pred));
      }
      if let Some(last) = p.path.segments.last()
        && let PathArguments::AngleBracketed(ab) = &last.arguments
      {
        return ab.args.iter().any(|arg| match arg {
          GenericArgument::Type(inner) => callback_check(inner, fn_bounds, pred),
          _ => false,
        });
      }
      false
    }
    _ => false,
  }
}

fn fn_bound_matches(bound: &TypeParamBound, pred: &dyn Fn(&Type) -> bool) -> bool {
  let TypeParamBound::Trait(tb) = bound else {
    return false;
  };
  let Some(last) = tb.path.segments.last() else {
    return false;
  };
  if !matches!(last.ident.to_string().as_str(), "Fn" | "FnMut" | "FnOnce") {
    return false;
  }
  match &last.arguments {
    PathArguments::Parenthesized(paren) => {
      paren.inputs.iter().any(|arg| pred(&arg.ty))
        || matches!(&paren.output, ReturnType::Type(_, out) if pred(out.as_ref()))
    }
    _ => false,
  }
}

fn type_mentions_ident(ty: &Type, needle: &str) -> bool {
  type_mentions_any(ty, &[needle])
}

fn type_mentions_any(ty: &Type, needles: &[&str]) -> bool {
  struct Finder<'a> {
    needles: &'a [&'a str],
    found: bool,
  }
  impl<'ast> Visit<'ast> for Finder<'_> {
    fn visit_ident(&mut self, i: &'ast syn::Ident) {
      if self.needles.iter().any(|n| i == n) {
        self.found = true;
      }
    }
  }
  let mut finder = Finder {
    needles,
    found: false,
  };
  finder.visit_type(ty);
  finder.found
}

fn type_contains_mut_ref(ty: &Type) -> bool {
  struct MutRefFinder {
    found: bool,
  }
  impl<'ast> Visit<'ast> for MutRefFinder {
    fn visit_type_reference(&mut self, r: &'ast syn::TypeReference) {
      if r.mutability.is_some() {
        self.found = true;
      }
      syn::visit::visit_type_reference(self, r);
    }
  }
  let mut finder = MutRefFinder { found: false };
  finder.visit_type(ty);
  finder.found
}

fn scan_tokens_for_forbidden_token(
  ctx: &FileCtx<'_>,
  node: &impl quote::ToTokens,
  report: &mut Report,
) {
  let stream = node.to_token_stream();
  scan_token_stream_for_ident(ctx, &stream, report, true, false);
}

fn check_macro_tokens(
  ctx: &FileCtx<'_>,
  path: &syn::Path,
  tokens: &TokenStream,
  report: &mut Report,
) {
  let is_thread_local = path
    .segments
    .last()
    .is_some_and(|seg| seg.ident == "thread_local");
  if is_thread_local {
    let mut leaked = Vec::new();
    collect_thread_local_leaks(tokens, &mut leaked);
    for (ident, line) in leaked {
      report.findings.push(Finding {
        rule: "rule(i)/thread-local",
        location: ctx.loc(line),
        detail: format!("`thread_local!` mentions `{ident}`, which would outlive a call"),
      });
    }
  }
  scan_token_stream_for_ident(ctx, tokens, report, !ctx.token_allowed, ctx.is_hold);
}

fn collect_thread_local_leaks(stream: &TokenStream, out: &mut Vec<(String, usize)>) {
  for tt in stream.clone() {
    match tt {
      TokenTree::Group(g) => collect_thread_local_leaks(&g.stream(), out),
      TokenTree::Ident(id) => {
        let name = id.to_string();
        if STATE_OR_LEND.contains(&name.as_str())
          || STORED_NAMES.contains(&name.as_str())
          || HOLDER_CONCRETE.contains(&name.as_str())
        {
          out.push((name, id.span().start().line));
        }
      }
      _ => {}
    }
  }
}

fn scan_token_stream_for_ident(
  ctx: &FileCtx<'_>,
  stream: &TokenStream,
  report: &mut Report,
  forbid_token: bool,
  forbid_arc_mut: bool,
) {
  for tt in stream.clone() {
    match tt {
      TokenTree::Group(g) => {
        scan_token_stream_for_ident(ctx, &g.stream(), report, forbid_token, forbid_arc_mut);
      }
      TokenTree::Ident(id) => {
        let name = id.to_string();
        let line = id.span().start().line;
        if forbid_token && (name == "Token" || name == "TOKEN") {
          report.findings.push(Finding {
            rule: "rule(ii)/token-module",
            location: ctx.loc(line),
            detail: format!(
              "`{name}` named outside `hold.rs`, `execute/`, `collect/` and `request/`"
            ),
          });
        }
        if name == "from_utf8_unchecked" || name == "from_utf8_unchecked_mut" {
          report.findings.push(Finding {
            rule: "module/from-utf8-unchecked",
            location: ctx.loc(line),
            detail: format!("`{name}` is forbidden in crate sources"),
          });
        }
        if forbid_arc_mut && FORBIDDEN_ARC_MUT.contains(&name.as_str()) {
          report.findings.push(Finding {
            rule: "module/arc-mut",
            location: ctx.loc(line),
            detail: format!("`{name}` is forbidden in `hold.rs`"),
          });
        }
      }
      _ => {}
    }
  }
}

fn scan_block_general(
  ctx: &FileCtx<'_>,
  block: &Block,
  hold_fn: Option<&str>,
  report: &mut Report,
) {
  let mut visitor = GeneralExprVisitor {
    ctx,
    hold_fn,
    report,
  };
  visitor.visit_block(block);
}

fn scan_expr_general(ctx: &FileCtx<'_>, expr: &Expr, hold_fn: Option<&str>, report: &mut Report) {
  let mut visitor = GeneralExprVisitor {
    ctx,
    hold_fn,
    report,
  };
  visitor.visit_expr(expr);
}

struct GeneralExprVisitor<'a, 'b> {
  ctx: &'a FileCtx<'a>,
  hold_fn: Option<&'a str>,
  report: &'b mut Report,
}

impl<'ast> Visit<'ast> for GeneralExprVisitor<'_, '_> {
  fn visit_item(&mut self, item: &'ast Item) {
    if is_cfg_test(item_attrs(item)) {
      return;
    }
    check_items(self.ctx, core::slice::from_ref(item), self.report);
  }

  fn visit_macro(&mut self, mac: &'ast syn::Macro) {
    check_macro_tokens(self.ctx, &mac.path, &mac.tokens, self.report);
  }

  fn visit_expr_path(&mut self, ep: &'ast syn::ExprPath) {
    if let Some(last) = ep.path.segments.last() {
      let name = last.ident.to_string();
      let line = last.ident.span().start().line;
      if !self.ctx.token_allowed && (name == "Token" || name == "TOKEN") {
        self.report.findings.push(Finding {
          rule: "rule(ii)/token-module",
          location: self.ctx.loc(line),
          detail: format!(
            "`{name}` named outside `hold.rs`, `execute/`, `collect/` and `request/`"
          ),
        });
      }
      if name == "from_utf8_unchecked" || name == "from_utf8_unchecked_mut" {
        self.report.findings.push(Finding {
          rule: "module/from-utf8-unchecked",
          location: self.ctx.loc(line),
          detail: format!("`{name}` is forbidden in crate sources"),
        });
      }
      if self.ctx.is_hold {
        if FORBIDDEN_ARC_MUT.contains(&name.as_str()) {
          self.report.findings.push(Finding {
            rule: "module/arc-mut",
            location: self.ctx.loc(line),
            detail: format!("`{name}` is forbidden in `hold.rs`"),
          });
        }
        if name == "as_ref" {
          if self.hold_fn == Some("capture") {
            self.report.capture_as_ref_sites += 1;
            if self.report.capture_as_ref_sites > 1 {
              self.report.findings.push(Finding {
                rule: "module/as-ref",
                location: self.ctx.loc(line),
                detail: "more than one `as_ref` call on the source in `hold.rs::capture`"
                  .to_string(),
              });
            }
          } else {
            self.report.findings.push(Finding {
              rule: "module/as-ref",
              location: self.ctx.loc(line),
              detail: "`as_ref` called in `hold.rs` outside `capture`".to_string(),
            });
          }
        }
      }
    }
    syn::visit::visit_expr_path(self, ep);
  }

  fn visit_expr_method_call(&mut self, call: &'ast syn::ExprMethodCall) {
    let name = call.method.to_string();
    let line = call.method.span().start().line;
    if name == "from_utf8_unchecked" || name == "from_utf8_unchecked_mut" {
      self.report.findings.push(Finding {
        rule: "module/from-utf8-unchecked",
        location: self.ctx.loc(line),
        detail: format!("`{name}` is forbidden in crate sources"),
      });
    }
    if self.ctx.is_hold {
      if FORBIDDEN_ARC_MUT.contains(&name.as_str()) {
        self.report.findings.push(Finding {
          rule: "module/arc-mut",
          location: self.ctx.loc(line),
          detail: format!("`{name}` is forbidden in `hold.rs`"),
        });
      }
      if name == "as_ref" {
        let is_nonnull_ptr = self.hold_fn == Some("load") && is_ptr_field_expr(&call.receiver);
        if !is_nonnull_ptr {
          if self.hold_fn == Some("capture") {
            self.report.capture_as_ref_sites += 1;
            if self.report.capture_as_ref_sites > 1 {
              self.report.findings.push(Finding {
                rule: "module/as-ref",
                location: self.ctx.loc(line),
                detail: "more than one `as_ref` call on the source in `hold.rs::capture`"
                  .to_string(),
              });
            }
          } else {
            self.report.findings.push(Finding {
              rule: "module/as-ref",
              location: self.ctx.loc(line),
              detail: "`as_ref` called on a source in `hold.rs` outside `capture`".to_string(),
            });
          }
        }
      }
    }
    syn::visit::visit_expr_method_call(self, call);
  }
}

fn is_ptr_field_expr(expr: &Expr) -> bool {
  match expr {
    Expr::Field(ef) => matches!(&ef.member, syn::Member::Named(id) if id == "ptr"),
    Expr::Paren(ep) => is_ptr_field_expr(&ep.expr),
    Expr::Group(eg) => is_ptr_field_expr(&eg.expr),
    _ => false,
  }
}

// ── Rule (iii): `mem::take` / `mem::replace` / `mem::swap` on `ExecState` fields ─────────────────

#[derive(Clone, Copy, PartialEq, Eq)]
enum MemOp {
  Take,
  Replace,
  Swap,
}

fn classify_mem_call(expr: &Expr) -> Option<(MemOp, &syn::ExprCall)> {
  let Expr::Call(call) = expr else {
    return None;
  };
  Some((classify_mem_call_node(call)?, call))
}

fn classify_mem_call_node(call: &syn::ExprCall) -> Option<MemOp> {
  let Expr::Path(ep) = &*call.func else {
    return None;
  };
  if ep.qself.is_some() {
    return None;
  }
  let segs: Vec<String> = ep
    .path
    .segments
    .iter()
    .map(|s| s.ident.to_string())
    .collect();
  let is_mem_path = match segs.as_slice() {
    [op] => matches!(op.as_str(), "take" | "replace" | "swap"),
    [m, op] => m == "mem" && matches!(op.as_str(), "take" | "replace" | "swap"),
    [root, m, op] => {
      matches!(root.as_str(), "core" | "std")
        && m == "mem"
        && matches!(op.as_str(), "take" | "replace" | "swap")
    }
    _ => false,
  };
  if !is_mem_path {
    return None;
  }
  match segs.last()?.as_str() {
    "take" => Some(MemOp::Take),
    "replace" => Some(MemOp::Replace),
    "swap" => Some(MemOp::Swap),
    _ => None,
  }
}

#[derive(Clone, Debug, PartialEq, Eq)]
enum StateTarget {
  Whole,
  Field { recv: String, field: String },
}

fn extract_mut_state_target(
  expr: &Expr,
  exec_state_vars: &BTreeSet<String>,
) -> Option<StateTarget> {
  match expr {
    Expr::Reference(r) if r.mutability.is_some() => extract_state_place(&r.expr, exec_state_vars),
    Expr::Paren(p) => extract_mut_state_target(&p.expr, exec_state_vars),
    Expr::Group(g) => extract_mut_state_target(&g.expr, exec_state_vars),
    _ => extract_state_place(expr, exec_state_vars),
  }
}

fn extract_state_place(expr: &Expr, exec_state_vars: &BTreeSet<String>) -> Option<StateTarget> {
  match expr {
    Expr::Field(ef) => {
      let base = root_ident(&ef.base)?;
      if !exec_state_vars.contains(&base) {
        return None;
      }
      let field = match &ef.member {
        syn::Member::Named(id) => id.to_string(),
        syn::Member::Unnamed(idx) => idx.index.to_string(),
      };
      Some(StateTarget::Field { recv: base, field })
    }
    Expr::Path(ep) if ep.qself.is_none() => {
      let id = ep.path.get_ident()?.to_string();
      exec_state_vars.contains(&id).then_some(StateTarget::Whole)
    }
    Expr::Paren(p) => extract_state_place(&p.expr, exec_state_vars),
    Expr::Group(g) => extract_state_place(&g.expr, exec_state_vars),
    Expr::Unary(u) if matches!(u.op, syn::UnOp::Deref(_)) => {
      extract_state_place(&u.expr, exec_state_vars)
    }
    _ => None,
  }
}

fn root_ident(expr: &Expr) -> Option<String> {
  match expr {
    Expr::Path(ep) if ep.qself.is_none() => ep.path.get_ident().map(ToString::to_string),
    Expr::Paren(p) => root_ident(&p.expr),
    Expr::Group(g) => root_ident(&g.expr),
    Expr::Unary(u) if matches!(u.op, syn::UnOp::Deref(_)) => root_ident(&u.expr),
    _ => None,
  }
}

fn check_exec_state_takes(
  ctx: &FileCtx<'_>,
  fn_name: &str,
  block: &Block,
  exec_state_vars: &BTreeSet<String>,
  report: &mut Report,
) {
  let mut verified_calls: BTreeSet<(usize, usize)> = BTreeSet::new();

  // Check top-level `let [mut] var = mem::{take,replace}(&mut state.field, ...);` statements.
  for (idx, stmt) in block.stmts.iter().enumerate() {
    let Stmt::Local(local) = stmt else {
      continue;
    };
    let Some(init) = &local.init else {
      continue;
    };
    if init.diverge.is_some() {
      continue;
    }
    let Some((op, call)) = classify_mem_call(&init.expr) else {
      continue;
    };
    if !matches!(op, MemOp::Take | MemOp::Replace) {
      continue;
    }
    let Some(first_arg) = call.args.first() else {
      continue;
    };
    let Some(StateTarget::Field { recv, field }) =
      extract_mut_state_target(first_arg, exec_state_vars)
    else {
      continue;
    };
    let Some(var) = pat_ident(&local.pat) else {
      continue;
    };
    let start = call.func.span().start();
    let line = start.line;
    verified_calls.insert((start.line, start.column));
    match verify_restored_in_stmts(&block.stmts[idx + 1..], &recv, &field, &var, false) {
      RestoreOutcome::Restored => {
        report.takes_verified += 1;
      }
      RestoreOutcome::Open => {
        report.findings.push(Finding {
          rule: "rule(iii)/take",
          location: ctx.loc(line),
          detail: format!(
            "`{fn_name}` takes `{recv}.{field}` into `{var}` and can exit without writing `{var}` \
             back to `{recv}.{field}`"
          ),
        });
      }
      RestoreOutcome::Escaped(reason) => {
        report.findings.push(Finding {
          rule: "rule(iii)/take",
          location: ctx.loc(line),
          detail: format!("`{fn_name}` takes `{recv}.{field}` into `{var}`: {reason}"),
        });
      }
    }
  }

  // Flag any other `mem::{take,replace,swap}` touching an `ExecState` or its fields anywhere in
  // the function body (e.g. direct return, nested expression, whole-state take, or `mem::swap`).
  struct UnverifiedMemVisitor<'a, 'b> {
    ctx: &'a FileCtx<'a>,
    fn_name: &'a str,
    exec_state_vars: &'a BTreeSet<String>,
    verified_calls: &'a BTreeSet<(usize, usize)>,
    report: &'b mut Report,
  }
  impl<'ast> Visit<'ast> for UnverifiedMemVisitor<'_, '_> {
    fn visit_item(&mut self, _i: &'ast Item) {}

    fn visit_expr_call(&mut self, call: &'ast syn::ExprCall) {
      if let Some(op) = classify_mem_call_node(call) {
        let start = call.func.span().start();
        if !self.verified_calls.contains(&(start.line, start.column)) {
          let touches_state = call
            .args
            .iter()
            .any(|arg| extract_mut_state_target(arg, self.exec_state_vars).is_some());
          if touches_state {
            let (rule, op_name) = match op {
              MemOp::Take => ("rule(iii)/take", "mem::take"),
              MemOp::Replace => ("rule(iii)/take", "mem::replace"),
              MemOp::Swap => ("rule(iii)/swap", "mem::swap"),
            };
            self.report.findings.push(Finding {
              rule,
              location: self.ctx.loc(start.line),
              detail: format!(
                "`{}` uses `{op_name}` on `ExecState` without restoring the same field on every \
                 path",
                self.fn_name
              ),
            });
          }
        }
      }
      syn::visit::visit_expr_call(self, call);
    }
  }

  let mut visitor = UnverifiedMemVisitor {
    ctx,
    fn_name,
    exec_state_vars,
    verified_calls: &verified_calls,
    report,
  };
  visitor.visit_block(block);
}

#[derive(Debug, Clone, PartialEq, Eq)]
enum RestoreOutcome {
  /// The taken value was written back to the exact same `recv.field` on every path through this
  /// slice (or every path diverged after writing it back).
  Restored,
  /// Control fell through without restoring `recv.field` yet, and no early exit escaped.
  Open,
  /// A path escaped (early `return`, `?`, loop exit, or move of `var`) before `recv.field = var`.
  Escaped(String),
}

fn verify_restored_in_stmts(
  stmts: &[Stmt],
  recv: &str,
  field: &str,
  var: &str,
  in_loop: bool,
) -> RestoreOutcome {
  let mut restored = false;
  for stmt in stmts {
    if restored {
      return RestoreOutcome::Restored;
    }
    match stmt {
      Stmt::Local(local) => {
        if let Some(init) = &local.init {
          if expr_has_early_exit(&init.expr) {
            return RestoreOutcome::Escaped(
              "early return or `?` in local initialiser before restoring field".to_string(),
            );
          }
          if let Some((_, diverge)) = &init.diverge {
            match verify_restored_in_expr(diverge, recv, field, var, in_loop) {
              RestoreOutcome::Restored => {}
              RestoreOutcome::Open if in_loop && expr_ends_in_unlabeled_loop_jump(diverge) => {}
              RestoreOutcome::Open => {
                return RestoreOutcome::Escaped(
                  "`let ... else` diverges without restoring field".to_string(),
                );
              }
              RestoreOutcome::Escaped(reason) => return RestoreOutcome::Escaped(reason),
            }
          }
        }
      }
      Stmt::Expr(expr, _) => match verify_restored_in_expr(expr, recv, field, var, in_loop) {
        RestoreOutcome::Restored => restored = true,
        RestoreOutcome::Open => {}
        RestoreOutcome::Escaped(reason) => return RestoreOutcome::Escaped(reason),
      },
      Stmt::Item(_) | Stmt::Macro(_) => {}
    }
  }
  if restored {
    RestoreOutcome::Restored
  } else {
    RestoreOutcome::Open
  }
}

fn verify_restored_in_expr(
  expr: &Expr,
  recv: &str,
  field: &str,
  var: &str,
  in_loop: bool,
) -> RestoreOutcome {
  match expr {
    Expr::Assign(assign) => {
      if is_field_of(&assign.left, recv, field) && is_bare_ident(&assign.right, var) {
        return RestoreOutcome::Restored;
      }
      if expr_has_early_exit(&assign.left) || expr_has_early_exit(&assign.right) {
        return RestoreOutcome::Escaped(
          "early return or `?` in assignment before restoring field".to_string(),
        );
      }
      RestoreOutcome::Open
    }
    Expr::Return(_) => {
      RestoreOutcome::Escaped("`return` reached before restoring field".to_string())
    }
    Expr::Try(_) => RestoreOutcome::Escaped("`?` reached before restoring field".to_string()),
    Expr::Block(eb) => verify_restored_in_stmts(&eb.block.stmts, recv, field, var, in_loop),
    Expr::If(eif) => {
      if expr_has_early_exit(&eif.cond) {
        return RestoreOutcome::Escaped(
          "early return or `?` in `if` condition before restoring field".to_string(),
        );
      }
      let then_out = verify_restored_in_stmts(&eif.then_branch.stmts, recv, field, var, in_loop);
      if let RestoreOutcome::Escaped(reason) = then_out {
        return RestoreOutcome::Escaped(reason);
      }
      if let Some((_, else_expr)) = &eif.else_branch {
        let then_diverges = block_always_diverges(&eif.then_branch);
        let else_out = verify_restored_in_expr(else_expr, recv, field, var, in_loop);
        if let RestoreOutcome::Escaped(reason) = else_out {
          return RestoreOutcome::Escaped(reason);
        }
        let else_diverges = expr_always_diverges(else_expr);
        match (then_out, else_out) {
          (RestoreOutcome::Restored, RestoreOutcome::Restored) => RestoreOutcome::Restored,
          (RestoreOutcome::Restored, _) if else_diverges => RestoreOutcome::Restored,
          (_, RestoreOutcome::Restored) if then_diverges => RestoreOutcome::Restored,
          _ => RestoreOutcome::Open,
        }
      } else {
        RestoreOutcome::Open
      }
    }
    Expr::Match(em) => {
      if expr_has_early_exit(&em.expr) {
        return RestoreOutcome::Escaped(
          "early return or `?` in `match` scrutinee before restoring field".to_string(),
        );
      }
      let mut all_restored = !em.arms.is_empty();
      for arm in &em.arms {
        let arm_out = verify_restored_in_expr(&arm.body, recv, field, var, in_loop);
        match arm_out {
          RestoreOutcome::Escaped(reason) => return RestoreOutcome::Escaped(reason),
          RestoreOutcome::Open => all_restored = false,
          RestoreOutcome::Restored => {}
        }
      }
      if all_restored {
        RestoreOutcome::Restored
      } else {
        RestoreOutcome::Open
      }
    }
    Expr::ForLoop(ef) => {
      if expr_has_early_exit(&ef.expr) {
        return RestoreOutcome::Escaped(
          "early return or `?` in `for` iterator before restoring field".to_string(),
        );
      }
      if let RestoreOutcome::Escaped(reason) =
        verify_restored_in_stmts(&ef.body.stmts, recv, field, var, true)
      {
        return RestoreOutcome::Escaped(reason);
      }
      RestoreOutcome::Open
    }
    Expr::While(ew) => {
      if expr_has_early_exit(&ew.cond) {
        return RestoreOutcome::Escaped(
          "early return or `?` in `while` condition before restoring field".to_string(),
        );
      }
      if let RestoreOutcome::Escaped(reason) =
        verify_restored_in_stmts(&ew.body.stmts, recv, field, var, true)
      {
        return RestoreOutcome::Escaped(reason);
      }
      RestoreOutcome::Open
    }
    Expr::Loop(el) => {
      if let RestoreOutcome::Escaped(reason) =
        verify_restored_in_stmts(&el.body.stmts, recv, field, var, true)
      {
        return RestoreOutcome::Escaped(reason);
      }
      RestoreOutcome::Open
    }
    other => {
      if expr_has_early_exit(other) {
        RestoreOutcome::Escaped("early return or `?` before restoring field".to_string())
      } else {
        RestoreOutcome::Open
      }
    }
  }
}

fn expr_ends_in_unlabeled_loop_jump(expr: &Expr) -> bool {
  match expr {
    Expr::Continue(c) => c.label.is_none(),
    Expr::Break(b) => b.label.is_none() && b.expr.is_none(),
    Expr::Block(eb) => eb.block.stmts.last().is_some_and(|stmt| match stmt {
      Stmt::Expr(inner, _) => expr_ends_in_unlabeled_loop_jump(inner),
      _ => false,
    }),
    _ => false,
  }
}

fn is_field_of(expr: &Expr, recv: &str, field: &str) -> bool {
  match expr {
    Expr::Field(ef) => {
      root_ident(&ef.base).as_deref() == Some(recv)
        && matches!(&ef.member, syn::Member::Named(id) if id == field)
    }
    Expr::Paren(p) => is_field_of(&p.expr, recv, field),
    Expr::Group(g) => is_field_of(&g.expr, recv, field),
    _ => false,
  }
}

fn is_bare_ident(expr: &Expr, name: &str) -> bool {
  match expr {
    Expr::Path(ep) if ep.qself.is_none() => ep.path.is_ident(name),
    Expr::Paren(p) => is_bare_ident(&p.expr, name),
    Expr::Group(g) => is_bare_ident(&g.expr, name),
    _ => false,
  }
}

fn expr_has_early_exit(expr: &Expr) -> bool {
  struct ExitFinder {
    found: bool,
  }
  impl<'ast> Visit<'ast> for ExitFinder {
    fn visit_expr_closure(&mut self, _: &'ast syn::ExprClosure) {}
    fn visit_item(&mut self, _: &'ast Item) {}
    fn visit_expr_return(&mut self, _: &'ast syn::ExprReturn) {
      self.found = true;
    }
    fn visit_expr_try(&mut self, _: &'ast syn::ExprTry) {
      self.found = true;
    }
  }
  let mut finder = ExitFinder { found: false };
  finder.visit_expr(expr);
  finder.found
}

fn block_always_diverges(block: &Block) -> bool {
  block.stmts.last().is_some_and(|stmt| match stmt {
    Stmt::Expr(expr, _) => expr_always_diverges(expr),
    _ => false,
  })
}

fn expr_always_diverges(expr: &Expr) -> bool {
  match expr {
    Expr::Return(_) => true,
    Expr::Block(b) => block_always_diverges(&b.block),
    Expr::If(i) => {
      block_always_diverges(&i.then_branch)
        && i
          .else_branch
          .as_ref()
          .is_some_and(|(_, e)| expr_always_diverges(e))
    }
    _ => false,
  }
}

// ── Selftest: every plant of §8.4.7 (f) plus positive control ────────────────────────────────────

struct PlantCase {
  name: &'static str,
  files: &'static [(&'static str, &'static str)],
  want_rule: Option<&'static str>,
}

const PLANT_CASES: &[PlantCase] = &[
  PlantCase {
    name: "two Executor parameters in one function",
    files: &[(
      "execute/mod.rs",
      r#"
      fn mix<'h, S, V, H: Hold<'h, S>>(a: &mut Executor<'h, S, V, H>, b: &mut Executor<'h, S, V, H>) {}
      "#,
    )],
    want_rule: Some("rule(i)/params"),
  },
  PlantCase {
    name: "a Stored returned from a helper",
    files: &[(
      "execute/mod.rs",
      r#"
      fn steal<'h, S, V, H: Hold<'h, S>>(state: &ExecState<'h, S, V, H>) -> <H::Store as Store<'h>>::Stored<Field<S>> {
        todo!()
      }
      "#,
    )],
    want_rule: Some("rule(i)/stored-return"),
  },
  PlantCase {
    name: "Token named in session/",
    files: &[(
      "session/mod.rs",
      r#"
      use crate::hold::TOKEN;
      fn peek() { let _ = TOKEN; }
      "#,
    )],
    want_rule: Some("rule(ii)/token-module"),
  },
  PlantCase {
    name: "mem::take of an ExecState field never put back",
    files: &[(
      "execute/mod.rs",
      r#"
      impl<'h, S, V, H: Hold<'h, S>> ExecState<'h, S, V, H> {
        fn drop_scratch(&mut self) {
          let _stolen = core::mem::take(&mut self.scratch);
        }
      }
      "#,
    )],
    want_rule: Some("rule(iii)/take"),
  },
  PlantCase {
    name: "mem::take of an ExecState field with an early return before restore",
    files: &[(
      "execute/mod.rs",
      r#"
      impl<'h, S, V, H: Hold<'h, S>> ExecState<'h, S, V, H> {
        fn leaky(&mut self, bail: bool) {
          let scratch = core::mem::take(&mut self.scratch);
          if bail {
            return;
          }
          self.scratch = scratch;
        }
      }
      "#,
    )],
    want_rule: Some("rule(iii)/take"),
  },
  PlantCase {
    name: "mem::swap on an ExecState field",
    files: &[(
      "execute/mod.rs",
      r#"
      impl<'h, S, V, H: Hold<'h, S>> ExecState<'h, S, V, H> {
        fn swap_out(&mut self, other: &mut Vec<u8>) {
          core::mem::swap(&mut self.scratch_sets, other);
        }
      }
      "#,
    )],
    want_rule: Some("rule(iii)/swap"),
  },
  PlantCase {
    name: "Stored kept in a thread_local!",
    files: &[(
      "execute/mod.rs",
      r#"
      thread_local! {
        static CACHE: core::cell::RefCell<Option<StoredPtr<u8>>> = const { core::cell::RefCell::new(None) };
      }
      "#,
    )],
    want_rule: Some("rule(i)/thread-local"),
  },
  PlantCase {
    name: "non-allowlisted struct field holding Stored",
    files: &[(
      "execute/mod.rs",
      r#"
      struct Smuggler<S> {
        kept: StoredPtr<S>,
      }
      "#,
    )],
    want_rule: Some("rule(i)/field"),
  },
  PlantCase {
    name: "callback taking &mut ExecState",
    files: &[(
      "execute/mod.rs",
      r#"
      fn with_state<'h, S, V, H: Hold<'h, S>>(f: impl FnOnce(&mut ExecState<'h, S, V, H>)) {}
      "#,
    )],
    want_rule: Some("rule(i)/callback"),
  },
  PlantCase {
    name: "pub fn returning a Token",
    files: &[(
      "hold.rs",
      r#"
      pub fn leak_token() -> Token { TOKEN }
      "#,
    )],
    want_rule: Some("rule(ii)/pub-token"),
  },
  PlantCase {
    name: "pub fn passing Token to a caller's closure",
    files: &[(
      "hold.rs",
      r#"
      pub fn with_token(f: impl FnOnce(Token)) { f(TOKEN) }
      "#,
    )],
    want_rule: Some("rule(ii)/pub-token"),
  },
  PlantCase {
    name: "second as_ref on the source outside capture",
    files: &[(
      "hold.rs",
      r#"
      fn capture<S: AsRef<[u8]>>(source: &Arc<S>) {
        let _ = <S as AsRef<[u8]>>::as_ref(&**source);
      }
      fn source<S: AsRef<[u8]>>(source: &Arc<S>) {
        let _ = source.as_ref();
      }
      "#,
    )],
    want_rule: Some("module/as-ref"),
  },
  PlantCase {
    name: "from_utf8_unchecked anywhere in crate",
    files: &[(
      "execute/mod.rs",
      r#"
      fn bad(bytes: &[u8]) -> &str {
        unsafe { core::str::from_utf8_unchecked(bytes) }
      }
      "#,
    )],
    want_rule: Some("module/from-utf8-unchecked"),
  },
  PlantCase {
    name: "Arc::get_mut in hold.rs",
    files: &[(
      "hold.rs",
      r#"
      fn mutate<S>(arc: &mut Arc<S>) {
        let _ = Arc::get_mut(arc);
      }
      "#,
    )],
    want_rule: Some("module/arc-mut"),
  },
  PlantCase {
    name: "hold.rs handing out &mut",
    files: &[(
      "hold.rs",
      r#"
      impl<S> Owned<S> {
        pub fn source_mut(&mut self) -> &mut S { todo!() }
      }
      "#,
    )],
    want_rule: Some("module/mut-out"),
  },
  PlantCase {
    name: "positive control: expand-style takes and capture-only as_ref pass",
    files: &[
      (
        "hold.rs",
        r#"
        fn load<T>(ptr_box: StoredPtr<T>) -> &T {
          unsafe { ptr_box.ptr.as_ref() }
        }
        fn capture<S: AsRef<[u8]>>(source: &Arc<S>) {
          let _ = <S as AsRef<[u8]>>::as_ref(&**source);
        }
        "#,
      ),
      (
        "execute/mod.rs",
        r#"
        impl<'h, S, V, H: Hold<'h, S>> ExecState<'h, S, V, H> {
          fn expand(&mut self, holder: &H, err: bool, items: &[Option<u32>]) -> usize {
            let mut sets = core::mem::take(&mut self.scratch_sets);
            let mut scratch = core::mem::take(&mut self.scratch);
            if err {
              sets.clear();
              self.scratch_sets = sets;
              self.scratch = scratch;
              return 0;
            }
            for item in items {
              let Some(value) = item else {
                continue;
              };
              if *value == 0 {
                break;
              }
            }
            sets.clear();
            self.scratch_sets = sets;
            self.scratch = scratch;
            1
          }
        }
        "#,
      ),
    ],
    want_rule: None,
  },
];

pub fn selftest() -> Result<usize, Vec<String>> {
  let mut problems = Vec::new();
  let root = scratch_dir();

  for (index, case) in PLANT_CASES.iter().enumerate() {
    let dir = root.join(format!("case{index}"));
    let _ = fs::remove_dir_all(&dir);
    for (rel, content) in case.files {
      let full = dir.join(rel);
      if let Some(parent) = full.parent()
        && let Err(err) = fs::create_dir_all(parent)
      {
        problems.push(format!("{}: {err}", case.name));
        continue;
      }
      if let Err(err) = fs::write(&full, content) {
        problems.push(format!("{}: {err}", case.name));
      }
    }

    let report = detect_in(&dir);
    if !report.parse_errors.is_empty() {
      problems.push(format!(
        "{}: parse error(s): {:?}",
        case.name, report.parse_errors
      ));
      continue;
    }

    match case.want_rule {
      Some(want) => {
        if !report.findings.iter().any(|f| f.rule == want) {
          problems.push(format!(
            "{}: expected finding `{want}`, got {:?}",
            case.name,
            report.findings.iter().map(|f| f.rule).collect::<Vec<_>>()
          ));
        }
      }
      None => {
        if !report.findings.is_empty() {
          problems.push(format!(
            "{}: positive control reported unexpected findings: {:?}",
            case.name, report.findings
          ));
        }
        if report.takes_verified != 2 || report.capture_as_ref_sites != 1 {
          problems.push(format!(
            "{}: positive control expected 2 verified takes and 1 capture as_ref, got {} and {}",
            case.name, report.takes_verified, report.capture_as_ref_sites
          ));
        }
      }
    }
  }

  let _ = fs::remove_dir_all(&root);

  if problems.is_empty() {
    Ok(PLANT_CASES.len())
  } else {
    Err(problems)
  }
}

fn scratch_dir() -> PathBuf {
  let stamp = std::time::SystemTime::now()
    .duration_since(std::time::UNIX_EPOCH)
    .map(|d| d.as_nanos())
    .unwrap_or_default();
  let dir = std::env::temp_dir().join(format!(
    "hold-census-selftest-{stamp}-{}",
    std::process::id()
  ));
  let _ = fs::create_dir_all(&dir);
  dir
}
