//! Enforces what `graphql-http-proto`'s principal binding rests on and its types cannot say.
//!
//! # Why a census rather than a type
//!
//! `binding` makes "this operation runs under its own principal, class and schema" a fact of
//! construction: each value between the question and the open operation has private fields, and is
//! made in one place out of the value before it. Five facts that argument needs are about the code
//! around the module, where its private fields say nothing:
//!
//! - **One session.** `Session`, `OpRequest` and `Owned` are public types of `graphql-proto`, so
//!   any module could open a second session beside the connection's, with operation ids of its own.
//!   They are named only in [`BINDING_FILES`], apart from [`EXEMPT`].
//! - **No answer made up.** `Authorized` has a public constructor and public fields, because the
//!   application fills it in. The machine writes one out in [`ANSWER_NEW`] alone, and names no
//!   function of it anywhere.
//! - **None derived.** A `Clone` or a `Default` that is derived builds one too, and no file spells
//!   how. So no `derive` stands on `Authorized`, nor on `Ops`.
//! - **One place that redeems an answer.** Only [`REDEEMED_BY`], where the application's answers
//!   arrive, names `authenticated`.
//! - **One ticket counter.** Only [`BUILT_BY`] name `Ops::new`, once each, so a connection counts
//!   its tickets and its operation ids once.
//!
//! The two caller sets are upper bounds: a machine that calls neither function passes.
//!
//! # Every spelling, or a refusal
//!
//! The names are watched, and not `Session::new` alone, because a type alias, a `Default` or a
//! `From` would each build one without that spelling. A second spelling of a watched name is
//! refused where it is written, whether a `use … as` or a type alias writes it. For a session type
//! that holds in `binding` too, since the new name could be used from outside. An `r#` is not part
//! of a name.
//!
//! The source is parsed. So prose is not code, and `let Authorized { principal, expires } = answer`
//! takes an answer apart and builds none. A macro's body is tokens and not syntax: a session type
//! is read there as anywhere else, and the other watched names are refused, because nothing there
//! says whether one is built, called or only mentioned. `Self` is the type it means, there too.
//!
//! What the walk does not read is refused as well: a file that does not parse, an `include!`, a
//! `#[path]`, and a `mod tests;` that is not test-only, since the walk skips the files of that
//! name. What stays outside is a name no file spells, which takes a procedural macro to write.
//!
//! # The driver
//!
//! `smear-reactor` hands the application's answer to the machine and could build one as well, and
//! then whom a request runs as would be the driver's to say. So its tree is read too, by the rules
//! about `Authorized` alone: it builds none, takes none apart, touches neither of its fields,
//! `principal` and `expires`, on any value, and does not call [`ANSWER_SETTER`]. The session's
//! types, `authenticated` and `Ops` are the machine's, and their rules stay with its tree.
//!
//! None of these names `Authorized`, so the census cannot see them, and a reader of the driver has
//! to:
//!
//! - **The pairing.** An answer told under another question's ticket. The machine checks that the
//!   ticket is the open one, and not that the answer is that question's.
//! - **The question.** Which `AuthInput`, peer and id the application is asked about. A driver that
//!   asked again with the first request's would run every later one as the first principal.
//! - **The principal after the answer.** The machine hands out clones of it with the actions for a
//!   spool and a download, and nothing holds the driver to the one of its own action.
//!
//! [`selftest`] plants one case for each of these rules in a tree that passes without it.

use std::{collections::BTreeMap, fs, mem, path::Path};

use proc_macro2::{TokenStream, TokenTree};
use syn::{
  Attribute, ExprField, ExprMethodCall, ExprPath, ExprStruct, Ident, ImplItem, ImplItemType, Item,
  ItemImpl, ItemMod, ItemStruct, ItemType, Macro, Member, PatStruct, TraitItem, Type, UseRename,
  ext::IdentExt as _,
  spanned::Spanned as _,
  visit::{self, Visit},
};

use crate::hold::{collect_rs_files, impl_item_attrs, is_cfg_test, item_attrs, trait_item_attrs};

/// One of the trees the census reads, and with it the rules that hold there.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum Tree {
  /// The machine's, which has every rule but those on what an answer holds.
  Machine,
  /// The driver's, which has the rules about the application's answer alone.
  Driver,
}

/// Every tree the census reads.
pub(crate) const TREES: [Tree; 2] = [Tree::Machine, Tree::Driver];

impl Tree {
  /// The directory it is in.
  const fn root(self) -> &'static str {
    match self {
      Self::Machine => "graphql-http-proto/src",
      Self::Driver => "smear-reactor/src",
    }
  }

  /// Fewer files than this under its root, tests aside, and the census is looking at the wrong
  /// tree.
  const fn floor(self) -> usize {
    match self {
      Self::Machine => 10,
      Self::Driver => 5,
    }
  }

  /// The names of `binding` that it watches.
  const fn names(self) -> &'static [&'static str] {
    match self {
      Self::Machine => BINDING_NAMES,
      Self::Driver => &["Authorized"],
    }
  }
}

/// The fields of an `Authorized`, neither of which the driver has a use for.
const ANSWER_FIELDS: &[&str] = &["principal", "expires"];

/// The method that sets the second of them.
const ANSWER_SETTER: &str = "with_expiry";

/// The files that are `binding`, its tests aside. A file that joins it is a change to this list.
const BINDING_FILES: &[&str] = &["binding/mod.rs", "binding/mint.rs"];

/// The types of `graphql-proto` that only `binding` names.
///
/// A name is all the walk reads, so `Cow::Owned` is refused too. `Cow::from` says the same.
const SESSION_TYPES: &[&str] = &["Session", "OpRequest", "Owned"];

/// A session type named outside `binding`, and how often: `(file, owner, name, occurrences)`.
///
/// `Handler` is the application's resolver, so its bound has to say what holds the document.
const EXEMPT: &[(&str, &str, &str, usize)] = &[("app.rs", "trait Handler", "Owned", 1)];

/// `binding`'s own names, each with a rule of its own.
const BINDING_NAMES: &[&str] = &["Authorized", "authenticated", "Ops"];

/// The one function that names `authenticated`.
const REDEEMED_BY: &str = "impl Connection::fn handle_authenticated";

/// The functions that name `Ops::new`, once each.
const BUILT_BY: &[&str] = &["impl Connection::fn new", "impl Connection::fn refusing"];

/// The one function that writes an `Ops` out field by field.
const OPS_NEW: &str = "impl Ops::fn new";

/// The one function that writes an `Authorized` out field by field. Only the application calls it.
const ANSWER_NEW: &str = "impl Authorized::fn new";

/// What the rules above watch. Each is declared once, under `binding`, or a rule watches nothing.
const DECLARED: &[&str] = &[
  "struct Authorized",
  ANSWER_NEW,
  "fn authenticated",
  "struct Ops",
  OPS_NEW,
];

/// One place the census refuses.
#[derive(Debug)]
pub(crate) struct Finding {
  rule: &'static str,
  /// `file:line`, or the file or the directory where no one line is at fault.
  location: String,
  detail: String,
}

/// What one run of the binding census read of one tree, and decided.
#[derive(Debug)]
pub(crate) struct Report {
  tree: Tree,
  files_read: usize,
  /// How often `binding` names each session type, and the two caller sets their functions.
  admitted: BTreeMap<&'static str, usize>,
  /// The lines that name a session type outside `binding`, by file, owner and name.
  outside: BTreeMap<(String, String, &'static str), Vec<usize>>,
  /// Where each of [`DECLARED`] is declared.
  declared: BTreeMap<&'static str, Vec<String>>,
  /// Where each of [`BUILT_BY`] builds an `Ops`.
  built: BTreeMap<&'static str, Vec<String>>,
  /// Where a type named `Connection` is declared.
  connections: Vec<String>,
  pub(crate) findings: Vec<Finding>,
}

/// Reads `tree` under `repository`.
pub(crate) fn detect(repository: &Path, tree: Tree) -> Report {
  let root = repository.join(tree.root());
  let mut paths = Vec::new();
  let listed = collect_rs_files(&root, &root, &mut paths);
  paths.sort();
  let mut files: Vec<_> = paths
    .into_iter()
    .map(|(file, path)| {
      let text = fs::read_to_string(path).map_err(|error| error.to_string());
      (file, text)
    })
    .collect();
  if let Err(error) = listed {
    files.push((tree.root().to_owned(), Err(error.to_string())));
  }
  read(tree, &files, tree.floor())
}

/// Reads `tree`, given as each file's path under its root, and its text or why there is none.
fn read(tree: Tree, files: &[(String, Result<String, String>)], floor: usize) -> Report {
  let mut report = Report::new(tree);
  for (file, text) in files {
    if is_test_file(file) {
      continue;
    }
    let parsed = match text {
      Ok(text) => syn::parse_file(text).map_err(|error| error.to_string()),
      Err(error) => Err(error.clone()),
    };
    match parsed {
      Ok(parsed) => {
        report.files_read += 1;
        let mut walk = Walk {
          tree,
          file,
          inside: tree == Tree::Machine && in_binding(file),
          owners: Vec::new(),
          selves: Vec::new(),
          report: &mut report,
        };
        walk.visit_file(&parsed);
      }
      Err(error) => report.refuse("unread", file.clone(), error),
    }
  }
  report.settle(floor);
  report
}

pub(crate) fn render(report: &Report) {
  println!();
  println!(
    "── Principal binding census ────────────────────────────────────────────────────────────────"
  );
  println!(
    "read: {} files of {}",
    report.files_read,
    report.tree.root()
  );
  for (name, times) in &report.admitted {
    println!("  `{name}`, where it may stand: {times}");
  }
  println!(
    "────────────────────────────────────────────────────────────────────────────────────────────"
  );
  println!();
}

pub(crate) fn verdict(report: &Report) -> bool {
  for finding in &report.findings {
    crate::error(&format!(
      "binding census [{}] {}: {}",
      finding.rule, finding.location, finding.detail
    ));
  }
  if report.findings.is_empty() {
    println!(
      "binding-census OK: {} files of {}",
      report.files_read,
      report.tree.root()
    );
  }
  report.findings.is_empty()
}

impl Report {
  fn new(tree: Tree) -> Self {
    Self {
      tree,
      files_read: 0,
      admitted: BTreeMap::new(),
      outside: BTreeMap::new(),
      declared: BTreeMap::new(),
      built: BTreeMap::new(),
      connections: Vec::new(),
      findings: Vec::new(),
    }
  }

  fn refuse(&mut self, rule: &'static str, location: String, detail: String) {
    self.findings.push(Finding {
      rule,
      location,
      detail,
    });
  }

  fn admit(&mut self, name: &'static str) {
    *self.admitted.entry(name).or_default() += 1;
  }

  /// Judges what takes the whole tree to judge.
  fn settle(&mut self, floor: usize) {
    if self.files_read < floor {
      let read = self.files_read;
      self.refuse(
        "unread",
        self.tree.root().to_owned(),
        format!("{read} files were read, and the tree has at least {floor}"),
      );
    }
    // The rest is about what `binding` declares, and who names that.
    if self.tree == Tree::Driver {
      return;
    }

    let mut outside = mem::take(&mut self.outside);
    for &(file, owner, name, times) in EXEMPT {
      let key = (file.to_owned(), owner.to_owned(), name);
      let found = outside.get(&key).map_or(0, Vec::len);
      if found == times {
        outside.remove(&key);
      } else if found == 0 {
        self.refuse(
          "declared",
          file.to_owned(),
          format!("`{owner}` does not name `{name}`, so its exemption is stale"),
        );
      }
    }
    for ((file, owner, name), lines) in outside {
      for line in lines {
        self.refuse(
          "session-type",
          format!("{file}:{line}"),
          format!(
            "`{owner}` names `{name}`. Only `binding` names the session's types, apart from what \
             `EXEMPT` counts, so that a connection has one session"
          ),
        );
      }
    }

    for (owner, places) in mem::take(&mut self.built) {
      for place in places.into_iter().skip(1) {
        self.refuse("ops", place, format!("`{owner}` builds a second `Ops`"));
      }
    }

    for place in mem::take(&mut self.connections).into_iter().skip(1) {
      self.refuse(
        "declared",
        place,
        "a second type is named `Connection`, and the caller sets are read by that name".to_owned(),
      );
    }

    for &item in DECLARED {
      let places = self.declared.remove(item).unwrap_or_default();
      if places.len() != 1 || !places.iter().all(|place| in_binding(place)) {
        self.refuse(
          "declared",
          "binding".to_owned(),
          format!("`{item}` is declared at {places:?}, and its rule needs one place in `binding`"),
        );
      }
    }
    for &name in SESSION_TYPES {
      if !self.admitted.contains_key(name) {
        self.refuse(
          "declared",
          "binding".to_owned(),
          format!("`binding` does not name `{name}`, so the census watches a name nobody writes"),
        );
      }
    }
  }
}

/// One file's walk.
struct Walk<'a> {
  tree: Tree,
  file: &'a str,
  /// Whether the file is part of `binding`.
  inside: bool,
  /// The items around the node, outermost first.
  owners: Vec<String>,
  /// The type each `impl` around the node is for, which is what `Self` names there.
  selves: Vec<Option<String>>,
  report: &'a mut Report,
}

impl Walk<'_> {
  fn owner(&self) -> String {
    self.owners.join("::")
  }

  fn place(&self, line: usize) -> String {
    format!("{}:{line}", self.file)
  }

  fn refuse(&mut self, rule: &'static str, line: usize, detail: String) {
    let place = self.place(line);
    self.report.refuse(rule, place, detail);
  }

  /// Walks an item under its own name.
  fn within(&mut self, owner: String, line: usize, walk: impl FnOnce(&mut Self)) {
    self.owners.push(owner);
    if let Some(item) = one_of(DECLARED, &self.owner()) {
      let place = self.place(line);
      self.report.declared.entry(item).or_default().push(place);
    }
    walk(self);
    self.owners.pop();
  }

  /// The type a name means here.
  fn meant(&self, name: Option<String>) -> Option<String> {
    if name.as_deref() == Some("Self") {
      self.selves.last().cloned().flatten()
    } else {
      name
    }
  }

  fn session_type(&mut self, name: &'static str, line: usize) {
    if self.tree == Tree::Driver {
      return;
    }
    if self.inside {
      self.report.admit(name);
    } else {
      let key = (self.file.to_owned(), self.owner(), name);
      self.report.outside.entry(key).or_default().push(line);
    }
  }

  /// A watched name that is given the spelling `to`. A session type outside `binding` is refused by
  /// its own name already.
  fn renamed(&mut self, name: &str, to: &str, line: usize) {
    let watched = one_of(self.tree.names(), name).is_some()
      || (self.inside && one_of(SESSION_TYPES, name).is_some());
    if watched {
      self.refuse(
        "renamed",
        line,
        format!("`{name}` is called `{to}` here, a name no rule reads"),
      );
    }
  }

  fn redeemed(&mut self, line: usize) {
    let owner = self.owner();
    if owner == REDEEMED_BY {
      self.report.admit("authenticated");
    } else {
      self.refuse(
        "redeem",
        line,
        format!("`{owner}` names `authenticated`, and only `{REDEEMED_BY}` may"),
      );
    }
  }

  fn built(&mut self, line: usize) {
    let owner = self.owner();
    if let Some(owner) = one_of(BUILT_BY, &owner) {
      let place = self.place(line);
      self.report.built.entry(owner).or_default().push(place);
      self.report.admit("Ops");
    } else {
      self.refuse(
        "ops",
        line,
        format!("`{owner}` builds an `Ops`, and only {BUILT_BY:?} may"),
      );
    }
  }

  /// Refuses a module whose file the walk skips or does not find.
  fn module(&mut self, module: &ItemMod, line: usize) {
    if module.content.is_none() && plain(&module.ident) == "tests" {
      self.refuse(
        "unread",
        line,
        "this `mod tests;` is not test-only, and the census skips the files of that name"
          .to_owned(),
      );
    }
    if module.attrs.iter().any(|attribute| says(attribute, "path")) {
      self.refuse(
        "unread",
        line,
        "a `#[path]` module can stand where the census does not look".to_owned(),
      );
    }
  }

  fn included(&mut self, line: usize) {
    self.refuse(
      "unread",
      line,
      "`include!` brings in code the census does not read".to_owned(),
    );
  }

  /// A field of an answer is touched in the driver, whatever the value is.
  fn answer_field(&mut self, rule: &'static str, name: &str, line: usize) {
    if self.tree == Tree::Driver && one_of(ANSWER_FIELDS, name).is_some() {
      self.refuse(
        rule,
        line,
        format!("a field `{name}` is touched here, and the driver has no use for what is in it"),
      );
    }
  }

  /// A method is called in the driver that changes an answer, whatever the value is.
  fn answer_method(&mut self, rule: &'static str, name: &str, line: usize) {
    if self.tree == Tree::Driver && name == ANSWER_SETTER {
      self.refuse(
        rule,
        line,
        format!("`{name}` is called here, and an answer is the application's to change"),
      );
    }
  }

  fn tokens(&mut self, tokens: TokenStream) {
    let mut is_field = false;
    for token in tokens {
      let was_dot = matches!(&token, TokenTree::Punct(punct) if punct.as_char() == '.');
      match token {
        TokenTree::Group(group) => self.tokens(group.stream()),
        TokenTree::Ident(ident) => {
          let written = plain(&ident);
          let line = line_of(&ident);
          if is_field {
            self.answer_field("macro", &written, line);
            self.answer_method("macro", &written, line);
          }
          let name = self.meant(Some(written.clone())).unwrap_or(written);
          if let Some(name) = one_of(SESSION_TYPES, &name) {
            self.session_type(name, line);
          } else if one_of(self.tree.names(), &name).is_some() {
            self.refuse(
              "macro",
              line,
              format!("`{name}` stands in a macro's tokens, which do not say what is done with it"),
            );
          } else if name == "include" {
            self.included(line);
          }
        }
        TokenTree::Punct(_) | TokenTree::Literal(_) => {}
      }
      is_field = was_dot;
    }
  }
}

impl<'ast> Visit<'ast> for Walk<'_> {
  fn visit_item(&mut self, item: &'ast Item) {
    if is_cfg_test(item_attrs(item)) {
      return;
    }
    let line = item.span().start().line;
    let owner = match item {
      Item::Const(item) => format!("const {}", plain(&item.ident)),
      Item::Enum(item) => format!("enum {}", plain(&item.ident)),
      Item::Fn(item) => format!("fn {}", plain(&item.sig.ident)),
      Item::Impl(item) => {
        let ty = named(&item.self_ty).unwrap_or_default();
        match &item.trait_ {
          Some((path, _)) => format!("impl {} for {ty}", last(path).unwrap_or_default()),
          None => format!("impl {ty}"),
        }
      }
      Item::Mod(item) => {
        self.module(item, line);
        format!("mod {}", plain(&item.ident))
      }
      Item::Static(item) => format!("static {}", plain(&item.ident)),
      Item::Struct(item) => format!("struct {}", plain(&item.ident)),
      Item::Trait(item) => format!("trait {}", plain(&item.ident)),
      Item::Type(item) => format!("type {}", plain(&item.ident)),
      Item::Union(item) => format!("union {}", plain(&item.ident)),
      Item::Use(_) => "use".to_owned(),
      _ => "an item".to_owned(),
    };
    if matches!(
      owner.as_str(),
      "struct Connection" | "enum Connection" | "union Connection" | "type Connection"
    ) {
      let place = self.place(line);
      self.report.connections.push(place);
    }
    self.within(owner, line, |walk| visit::visit_item(walk, item));
  }

  fn visit_impl_item(&mut self, item: &'ast ImplItem) {
    if is_cfg_test(impl_item_attrs(item)) {
      return;
    }
    let owner = match item {
      ImplItem::Const(item) => format!("const {}", plain(&item.ident)),
      ImplItem::Fn(item) => format!("fn {}", plain(&item.sig.ident)),
      ImplItem::Type(item) => format!("type {}", plain(&item.ident)),
      _ => "an item".to_owned(),
    };
    let line = item.span().start().line;
    self.within(owner, line, |walk| visit::visit_impl_item(walk, item));
  }

  fn visit_trait_item(&mut self, item: &'ast TraitItem) {
    if is_cfg_test(trait_item_attrs(item)) {
      return;
    }
    let owner = match item {
      TraitItem::Const(item) => format!("const {}", plain(&item.ident)),
      TraitItem::Fn(item) => format!("fn {}", plain(&item.sig.ident)),
      TraitItem::Type(item) => format!("type {}", plain(&item.ident)),
      _ => "an item".to_owned(),
    };
    let line = item.span().start().line;
    self.within(owner, line, |walk| visit::visit_trait_item(walk, item));
  }

  fn visit_item_struct(&mut self, item: &'ast ItemStruct) {
    let name = plain(&item.ident);
    let rule = match name.as_str() {
      "Authorized" => Some("answer"),
      "Ops" => Some("ops"),
      _ => None,
    };
    if let Some(rule) = rule
      && self.tree == Tree::Machine
      && item.attrs.iter().any(|attribute| says(attribute, "derive"))
    {
      self.refuse(
        rule,
        line_of(&item.ident),
        format!("a `derive` stands on `{name}`, and could build one where no rule looks"),
      );
    }
    visit::visit_item_struct(self, item);
  }

  fn visit_item_impl(&mut self, item: &'ast ItemImpl) {
    self.selves.push(named(&item.self_ty));
    visit::visit_item_impl(self, item);
    self.selves.pop();
  }

  fn visit_ident(&mut self, ident: &'ast Ident) {
    if let Some(name) = one_of(SESSION_TYPES, &plain(ident)) {
      self.session_type(name, line_of(ident));
    }
  }

  fn visit_token_stream(&mut self, tokens: &'ast TokenStream) {
    self.tokens(tokens.clone());
  }

  fn visit_macro(&mut self, node: &'ast Macro) {
    if last(&node.path).as_deref() == Some("include") {
      self.included(node.path.span().start().line);
    }
    visit::visit_macro(self, node);
  }

  fn visit_use_rename(&mut self, rename: &'ast UseRename) {
    let from = plain(&rename.ident);
    let to = plain(&rename.rename);
    let line = line_of(&rename.rename);
    self.renamed(&from, &to, line);
    let is_a_caller = self.tree == Tree::Machine && to == "Connection";
    if is_a_caller || one_of(self.tree.names(), &to).is_some() {
      self.refuse(
        "renamed",
        line,
        format!("`{from}` takes the name `{to}` here, which the rules read as another item's"),
      );
    }
    visit::visit_use_rename(self, rename);
  }

  fn visit_item_type(&mut self, alias: &'ast ItemType) {
    if let Some(name) = self.meant(named(&alias.ty)) {
      self.renamed(&name, &plain(&alias.ident), line_of(&alias.ident));
    }
    visit::visit_item_type(self, alias);
  }

  fn visit_impl_item_type(&mut self, alias: &'ast ImplItemType) {
    if let Some(name) = self.meant(named(&alias.ty)) {
      self.renamed(&name, &plain(&alias.ident), line_of(&alias.ident));
    }
    visit::visit_impl_item_type(self, alias);
  }

  fn visit_expr_struct(&mut self, literal: &'ast ExprStruct) {
    let line = literal.path.span().start().line;
    match self.meant(last(&literal.path)).as_deref() {
      Some("Authorized") if !self.inside || self.owner() != ANSWER_NEW => self.refuse(
        "answer",
        line,
        format!("an `Authorized` is written out here, and only `{ANSWER_NEW}` does that"),
      ),
      Some("Ops") if self.tree == Tree::Machine && (!self.inside || self.owner() != OPS_NEW) => {
        self.refuse(
          "ops",
          line,
          format!("an `Ops` is written out here, and only `{OPS_NEW}` does that"),
        )
      }
      _ => {}
    }
    visit::visit_expr_struct(self, literal);
  }

  fn visit_pat_struct(&mut self, pattern: &'ast PatStruct) {
    let is_answer = self.meant(last(&pattern.path)).as_deref() == Some("Authorized");
    if self.tree == Tree::Driver && is_answer {
      self.refuse(
        "answer",
        pattern.path.span().start().line,
        "an `Authorized` is taken apart here, and the driver has no use for what is in it"
          .to_owned(),
      );
    }
    visit::visit_pat_struct(self, pattern);
  }

  fn visit_expr_field(&mut self, field: &'ast ExprField) {
    // A method that borrows for itself has a field expression for its receiver too, so what is done
    // with the field makes no difference.
    if let Member::Named(name) = &field.member {
      self.answer_field("answer", &plain(name), line_of(name));
    }
    visit::visit_expr_field(self, field);
  }

  fn visit_expr_method_call(&mut self, call: &'ast ExprMethodCall) {
    self.answer_method("answer", &plain(&call.method), line_of(&call.method));
    visit::visit_expr_method_call(self, call);
  }

  fn visit_expr_path(&mut self, node: &'ast ExprPath) {
    let mut names = node
      .path
      .segments
      .iter()
      .rev()
      .map(|segment| &segment.ident);
    if let Some(name) = names.next() {
      let line = line_of(name);
      let of = names
        .next()
        .map(plain)
        .or_else(|| node.qself.as_ref().and_then(|qself| named(&qself.ty)));
      let of = self.meant(of);
      if of.as_deref() == Some("Authorized") {
        let name = plain(name);
        self.refuse(
          "answer",
          line,
          format!("`Authorized::{name}` is named here, and only the application builds an answer"),
        );
      } else if self.tree == Tree::Machine {
        match plain(name).as_str() {
          "authenticated" => self.redeemed(line),
          "new" if of.as_deref() == Some("Ops") => self.built(line),
          _ => {}
        }
      }
    }
    visit::visit_expr_path(self, node);
  }
}

/// Whether a place, or a file, is in one of [`BINDING_FILES`].
fn in_binding(place: &str) -> bool {
  BINDING_FILES.contains(&file_of(place))
}

/// The file of a place written `file:line`, or the file or directory it is on its own.
fn file_of(place: &str) -> &str {
  place.split_once(':').map_or(place, |(file, _)| file)
}

/// Whether a file holds tests alone, which its name says and [`Walk::module`] holds it to.
fn is_test_file(file: &str) -> bool {
  file
    .split('/')
    .any(|part| matches!(part, "tests" | "tests.rs"))
}

/// Whether an attribute is `word`, or can be it under a `cfg`.
fn says(attribute: &Attribute, word: &str) -> bool {
  let path = attribute.path();
  last(path).as_deref() == Some(word)
    || (path.is_ident("cfg_attr")
      && attribute
        .meta
        .require_list()
        .is_ok_and(|list| list.tokens.to_string().contains(word)))
}

fn one_of(names: &'static [&'static str], name: &str) -> Option<&'static str> {
  names.iter().copied().find(|watched| *watched == name)
}

/// An identifier's name, which an `r#` is no part of.
fn plain(ident: &Ident) -> String {
  ident.unraw().to_string()
}

fn line_of(ident: &Ident) -> usize {
  ident.span().start().line
}

fn last(path: &syn::Path) -> Option<String> {
  path.segments.last().map(|segment| plain(&segment.ident))
}

/// The last name of the path a type is, if it is one.
fn named(ty: &Type) -> Option<String> {
  match ty {
    Type::Path(ty) => last(&ty.path),
    Type::Paren(ty) => named(&ty.elem),
    Type::Group(ty) => named(&ty.elem),
    _ => None,
  }
}

/// A tree that passes: every watched name stands where it may, and a test file does what no other
/// file may.
const BASE: &[(&str, &str)] = &[
  (
    "app.rs",
    r#"
    pub trait Handler<A: App>:
      Resolve<'static, Bytes, A::Space, RequestContext<A>, graphql_proto::Owned<Bytes>>
    {
      fn begin(&mut self, cx: &RequestContext<A>) -> (A::Space, A::Value);
    }
    "#,
  ),
  (
    "binding/mint.rs",
    r#"
    use graphql_proto::{Owned, session::{OpRequest, Session}};

    pub struct Authorized<P> { pub principal: P, pub expires: Option<Expiry> }

    impl<P> Authorized<P> {
      pub const fn new(principal: P) -> Self {
        Self { principal, expires: None }
      }

      pub fn with_expiry(mut self, expiry: Expiry) -> Self {
        self.expires = Some(expiry);
        self
      }
    }

    pub(crate) fn authenticated<P>(
      pending: Pending,
      answer: Result<Authorized<P>, Denial>,
    ) -> Result<Authenticated<P>, Denial> {
      let Authorized { principal, expires } = answer?;
      Ok(Authenticated { principal, expires, ticket: pending.ticket })
    }

    pub(crate) struct Ops<A: App> {
      session: Session<Bytes, A::Space, RequestContext<A>>,
      tickets: TicketCounter,
    }

    impl<A: App> Ops<A> {
      pub(crate) fn new(limits: SessionLimits) -> Self {
        Self { session: Session::new(limits), tickets: TicketCounter::new() }
      }

      pub(crate) fn open(&mut self, holder: Owned<Bytes>) {
        self.session.open(OpRequest::new(holder));
      }
    }

    #[cfg(all(test, feature = "std"))]
    mod tests;
    "#,
  ),
  (
    "binding/mint/tests.rs",
    r#"
    type Answer = Authorized<Name>;

    fn asked() {
      let mut ops = Ops::new(SessionLimits::new(8));
      let answer = Authorized::new(Name("ada"));
      authenticated(ops.authenticate(), Ok(answer));
    }
    "#,
  ),
  (
    "binding/mod.rs",
    r#"
    mod mint;

    pub use mint::Authorized;
    pub(crate) use mint::{Ops, authenticated};
    "#,
  ),
  (
    "connection.rs",
    r#"
    use fulmar::proto::h1::Connection as Http;

    use crate::binding::{Authorized, Ops, authenticated};

    pub struct Connection<A: App> { http: Http, ops: Ops<A>, asked: Option<Pending> }

    impl<A: App> Connection<A> {
      pub fn new(limits: SessionLimits) -> Self {
        Self { http: Http::new(), ops: Ops::new(limits), asked: None }
      }

      pub fn refusing() -> Self {
        Self { http: Http::new(), ops: Ops::<A>::new(SessionLimits::new(1)), asked: None }
      }

      pub fn handle_authenticated(&mut self, answer: Result<Authorized<A::Principal>, Denial>) {
        if let Some(pending) = self.asked.take() {
          let who = authenticated(pending, answer);
        }
      }
    }

    #[cfg(test)]
    fn answer() -> Authorized<Name> {
      Authorized::new(Name("ada"))
    }
    "#,
  ),
  (
    "lib.rs",
    r#"
    //! A connection has one `Session`, and builds no `Authorized { principal, expires }`.

    mod app;
    mod binding;
    mod connection;
    "#,
  ),
];

/// The mints in short, with one attribute on `Authorized` and one on `Ops`.
macro_rules! mints {
  ($answer:literal, $ops:literal) => {
    concat!(
      "use graphql_proto::{Owned, session::{OpRequest, Session}};\n",
      $answer,
      " pub struct Authorized<P> { pub principal: P }\n",
      "impl<P> Authorized<P> { pub fn new(principal: P) -> Self { Self { principal } } }\n",
      "pub(crate) fn authenticated() {}\n",
      $ops,
      " pub(crate) struct Ops;\n",
      "impl Ops { fn new() -> Self { Self } }\n",
    )
  };
}

/// One file, added to [`BASE`] or put in place of its own, that turns the census red.
struct Plant {
  what: &'static str,
  file: &'static str,
  text: &'static str,
  /// The one rule that refuses it.
  rule: &'static str,
}

const PLANTS: &[Plant] = &[
  Plant {
    what: "a second session, through a type alias",
    file: "http/post.rs",
    text: "type S<A> = Session<Bytes, <A as App>::Space, RequestContext<A>>;",
    rule: "session-type",
  },
  Plant {
    what: "a session type imported under another name",
    file: "http/post.rs",
    text: "use graphql_proto::session::OpRequest as Request;",
    rule: "session-type",
  },
  Plant {
    what: "a session type written with an `r#`",
    file: "http/post.rs",
    text: "fn open(limits: SessionLimits) { let session = r#Session::new(limits); }",
    rule: "session-type",
  },
  Plant {
    what: "a session type in a macro",
    file: "http/post.rs",
    text: "fn open(limits: SessionLimits) { let sessions = vec![Session::new(limits)]; }",
    rule: "session-type",
  },
  Plant {
    what: "a session type in a file that `binding` gained",
    file: "binding/open.rs",
    text: "fn open(limits: SessionLimits) { let session = Session::new(limits); }",
    rule: "session-type",
  },
  Plant {
    what: "a second holder in the exempt bound",
    file: "app.rs",
    text: "pub trait Handler<A: App>: Resolve<Owned<Bytes>> + Into<Owned<Bytes>> {}",
    rule: "session-type",
  },
  Plant {
    what: "an exemption that matches nothing",
    file: "app.rs",
    text: "pub trait Handler<A: App>: Resolve<RequestContext<A>> {}",
    rule: "declared",
  },
  Plant {
    what: "a session type that leaves `binding` through a type alias",
    file: "binding/mod.rs",
    text: "pub(crate) type Operations<A> = Session<Bytes, <A as App>::Space, RequestContext<A>>;",
    rule: "renamed",
  },
  Plant {
    what: "a session type that leaves `binding` through an import",
    file: "binding/mod.rs",
    text: "pub(crate) use graphql_proto::session::OpRequest as Request;",
    rule: "renamed",
  },
  Plant {
    what: "an answer made up",
    file: "http/post.rs",
    text: "fn admit<P>(principal: P) -> Authorized<P> { Authorized { principal, expires: None } }",
    rule: "answer",
  },
  Plant {
    what: "an answer made up by its constructor",
    file: "http/post.rs",
    text: "fn admit<P>(principal: P) -> Authorized<P> { Authorized::new(principal) }",
    rule: "answer",
  },
  Plant {
    what: "the constructor of an answer, by its type in angle brackets",
    file: "http/post.rs",
    text: "fn admit<P>(principal: P) -> Authorized<P> { <Authorized<P>>::new(principal) }",
    rule: "answer",
  },
  Plant {
    what: "the constructor of an answer handed on as a value",
    file: "http/post.rs",
    text: "fn admits<P>() -> Admits<P> { crate::binding::Authorized::new }",
    rule: "answer",
  },
  Plant {
    what: "an answer that is there by default",
    file: "binding/mod.rs",
    text: "impl<P: Default> Default for Authorized<P> { fn default() -> Self { Self::new(d()) } }",
    rule: "answer",
  },
  Plant {
    what: "an answer made up by a constructor of its own",
    file: "binding/mod.rs",
    text: "impl<P> Authorized<P> { fn of(principal: P) -> Self { Self { principal, expires } } }",
    rule: "answer",
  },
  Plant {
    what: "an answer made up in a macro",
    file: "http/post.rs",
    text: "fn admit<P>(principal: P) { let all = vec![Authorized { principal, expires: None }]; }",
    rule: "macro",
  },
  Plant {
    what: "an answer made up in a macro, under `Self`",
    file: "binding/mod.rs",
    text: "impl<P> Authorized<P> { fn again(p: P) -> Self { dbg!(Self { principal: p }) } }",
    rule: "macro",
  },
  Plant {
    what: "an answer that can be cloned",
    file: "binding/mint.rs",
    text: mints!("#[derive(Clone)]", ""),
    rule: "answer",
  },
  Plant {
    what: "an answer that can be cloned under one feature",
    file: "binding/mint.rs",
    text: mints!("#[cfg_attr(feature = \"x\", derive(Clone))]", ""),
    rule: "answer",
  },
  Plant {
    what: "an answer imported under another name",
    file: "http/post.rs",
    text: "use crate::binding::Authorized as Answer;",
    rule: "renamed",
  },
  Plant {
    what: "an answer redeemed by the socket",
    file: "ws/init.rs",
    text: "fn init(pending: Pending, answer: Answer) { authenticated(pending, answer); }",
    rule: "redeem",
  },
  Plant {
    what: "the redeeming function handed on as a value",
    file: "http/post.rs",
    text: "fn redeem() -> Redeem { crate::binding::authenticated }",
    rule: "redeem",
  },
  Plant {
    what: "a second counter at `connection_ack`",
    file: "ws/init.rs",
    text: "fn connection_ack<A: App>(socket: &mut Socket<A>) { socket.ops = Ops::new(LIMITS); }",
    rule: "ops",
  },
  Plant {
    what: "a second counter, by its type in angle brackets",
    file: "ws/init.rs",
    text: "fn connection_ack<A: App>() -> Ops<A> { <Ops<A>>::new(LIMITS) }",
    rule: "ops",
  },
  Plant {
    what: "a second counter in another method of the connection",
    file: "connection/reset.rs",
    text: "impl<A: App> Connection<A> { fn reset(&mut self) { self.ops = Ops::new(LIMITS); } }",
    rule: "ops",
  },
  Plant {
    what: "a second counter in a trait's own `new`",
    file: "connection/reset.rs",
    text: "impl<A: App> Reset for Connection<A> { fn new() -> Ops<A> { Ops::new(LIMITS) } }",
    rule: "ops",
  },
  Plant {
    what: "two counters in one constructor",
    file: "connection.rs",
    text: "pub struct Connection<A: App>(Ops<A>, Ops<A>);
      impl<A: App> Connection<A> { fn new() -> Self { Self(Ops::new(ONE), Ops::new(TWO)) } }",
    rule: "ops",
  },
  Plant {
    what: "a counter that is there by default",
    file: "binding/mod.rs",
    text: "impl<A: App> Default for Ops<A> { fn default() -> Self { Self::new(LIMITS) } }",
    rule: "ops",
  },
  Plant {
    what: "a counter written out by a second function",
    file: "binding/mod.rs",
    text: "impl<A: App> Ops<A> { fn again(self) -> Self { Self { tickets: START, ..self } } }",
    rule: "ops",
  },
  Plant {
    what: "a counter written out in a macro, under `Self`",
    file: "binding/mod.rs",
    text: "impl<A: App> Ops<A> { fn next(self) -> Self { dbg!(Self { tickets: START, ..self }) } }",
    rule: "macro",
  },
  Plant {
    what: "a counter that is there by a `derive`",
    file: "binding/mint.rs",
    text: mints!("", "#[derive(Default)]"),
    rule: "ops",
  },
  Plant {
    what: "the counter under another name",
    file: "ws/init.rs",
    text: "type Operations<A> = Ops<A>;",
    rule: "renamed",
  },
  Plant {
    what: "another type under the connection's name",
    file: "ws/init.rs",
    text: "use super::Socket as Connection;",
    rule: "renamed",
  },
  Plant {
    what: "a second type with the connection's name",
    file: "ws/init.rs",
    text: "struct Connection;",
    rule: "declared",
  },
  Plant {
    what: "the redeeming function gone from `binding`",
    file: "binding/mint.rs",
    text: "use graphql_proto::{Owned, session::{OpRequest, Session}};
      pub struct Authorized<P> { pub principal: P }
      impl<P> Authorized<P> { pub fn new(principal: P) -> Self { Self { principal } } }
      pub(crate) struct Ops;
      impl Ops { fn new() -> Self { Self } }",
    rule: "declared",
  },
  Plant {
    what: "product code in a file the census skips",
    file: "http/post.rs",
    text: r#"#[cfg(any(test, feature = "std"))] mod tests;"#,
    rule: "unread",
  },
  Plant {
    what: "a module from another place",
    file: "http/post.rs",
    text: r#"#[path = "../../generated.rs"] mod generated;"#,
    rule: "unread",
  },
  Plant {
    what: "a module from another place on one platform",
    file: "http/post.rs",
    text: r#"#[cfg_attr(unix, path = "../../generated.rs")] mod generated;"#,
    rule: "unread",
  },
  Plant {
    what: "code included from another place",
    file: "http/post.rs",
    text: r#"include!("../../generated.rs");"#,
    rule: "unread",
  },
  Plant {
    what: "a file that does not parse",
    file: "http/post.rs",
    text: "fn status( {",
    rule: "unread",
  },
];

/// A driver that passes: it names the application's answer where it carries one, and nothing of what
/// is inside.
const DRIVER_BASE: &[(&str, &str)] = &[
  (
    "conn/host.rs",
    r#"
    use graphql_http_proto::{Authorized, Connection, Denial, Ticket};

    pub(crate) enum Done<A: App> {
      Authenticated { ticket: Ticket, answer: Result<Authorized<A::Principal>, Denial> },
      Revoked { ticket: Ticket },
    }

    pub(crate) fn answer<A: App>(machine: &mut Connection<A>, now: Now, done: Done<A>) {
      match done {
        Done::Authenticated { ticket, answer } => machine.handle_authenticated(now, ticket, answer),
        Done::Revoked { ticket } => machine.handle_revoke(now, ticket, "withdrawn"),
      }
    }

    fn hand_on<P>(answer: Authorized<P>) -> Authorized<P> { answer }
    "#,
  ),
  (
    "files.rs",
    r#"
    fn open<A: App>(action: Action<A>, files: &Files) {
      if let Action::OpenDownload { exchange, target, method, principal, head } = action {
        files.open(exchange, DownloadRequest { target, method, principal, head });
      }
    }

    fn resolve(holder: &graphql_proto::Owned<Bytes>) {}
    "#,
  ),
  (
    "lib.rs",
    r#"
    //! It builds no `Authorized { principal, expires }`.

    mod conn;
    mod files;

    #[cfg(all(test, feature = "tokio"))]
    mod tests;
    "#,
  ),
  (
    "tests/app.rs",
    r#"
    fn admit() -> Authorized<Member> { Authorized::new(Member).with_expiry(LATER) }
    "#,
  ),
];

const DRIVER_PLANTS: &[Plant] = &[
  Plant {
    what: "an answer made up by the driver",
    file: "admit.rs",
    text: "fn admit<P>(principal: P) -> Authorized<P> { Authorized { principal, expires: None } }",
    rule: "answer",
  },
  Plant {
    what: "an answer made up by the driver, by its constructor",
    file: "admit.rs",
    text: "fn admit<P>(principal: P) -> Authorized<P> { Authorized::new(principal) }",
    rule: "answer",
  },
  Plant {
    what: "an expiry put on an answer",
    file: "admit.rs",
    text: "fn extend<P>(a: Authorized<P>, e: Expiry) -> Authorized<P> { a.with_expiry(e) }",
    rule: "answer",
  },
  Plant {
    what: "an expiry put on an answer, by the method's path",
    file: "admit.rs",
    text: "fn extend<P>(a: Authorized<P>, e: Expiry) { Authorized::with_expiry(a, e); }",
    rule: "answer",
  },
  Plant {
    what: "an expiry put on an answer in a macro",
    file: "admit.rs",
    text: "fn extend<P>(a: Authorized<P>, e: Expiry) { dbg!(a.with_expiry(e)); }",
    rule: "macro",
  },
  Plant {
    what: "an answer made up under `Self`",
    file: "admit.rs",
    text: "impl<P> From<P> for Authorized<P> { fn from(p: P) -> Self { Self { principal: p } } }",
    rule: "answer",
  },
  Plant {
    what: "an answer made up in a macro, under `Self`",
    file: "admit.rs",
    text: "impl<P> From<P> for Authorized<P> { fn from(p: P) -> Self { dbg!(Self::new(p)) } }",
    rule: "macro",
  },
  Plant {
    what: "an answer made out of another",
    file: "admit.rs",
    text: "fn again<P>(answer: Authorized<P>) -> Authorized<P> { Authorized { ..answer } }",
    rule: "answer",
  },
  Plant {
    what: "an answer taken apart",
    file: "admit.rs",
    text: "fn look<P>(a: Authorized<P>) { let Authorized { principal, .. } = a; }",
    rule: "answer",
  },
  Plant {
    what: "an expiry taken off an answer",
    file: "admit.rs",
    text: "fn extend<P>(mut a: Authorized<P>) { a.expires = None; }",
    rule: "answer",
  },
  Plant {
    what: "a principal put in the place of another",
    file: "admit.rs",
    text: "fn swap<P>(mut a: Authorized<P>, other: P) { mem::replace(&mut a.principal, other); }",
    rule: "answer",
  },
  Plant {
    what: "an expiry taken by a method that borrows for itself",
    file: "admit.rs",
    text: "fn extend<P>(mut a: Authorized<P>) -> Authorized<P> { a.expires.take(); a }",
    rule: "answer",
  },
  Plant {
    what: "an expiry taken in a macro",
    file: "admit.rs",
    text: "fn extend<P>(mut a: Authorized<P>) { dbg!(a.expires.take()); }",
    rule: "macro",
  },
  Plant {
    what: "an answer imported by the driver under another name",
    file: "admit.rs",
    text: "use graphql_http_proto::Authorized as Answer;",
    rule: "renamed",
  },
  Plant {
    what: "an answer under an alias of the driver's",
    file: "admit.rs",
    text: "type Answer<P> = Authorized<P>;",
    rule: "renamed",
  },
  Plant {
    what: "an answer made up in a macro of the driver's",
    file: "admit.rs",
    text: "fn admit<P>(principal: P) { let all = vec![Authorized { principal, expires: None }]; }",
    rule: "macro",
  },
  Plant {
    what: "a file of the driver's that does not parse",
    file: "admit.rs",
    text: "fn admit( {",
    rule: "unread",
  },
  Plant {
    what: "code that the driver includes from another place",
    file: "admit.rs",
    text: r#"include!("../../generated.rs");"#,
    rule: "unread",
  },
  Plant {
    what: "a module of the driver's from another place",
    file: "admit.rs",
    text: r#"#[path = "../../generated.rs"] mod generated;"#,
    rule: "unread",
  },
  Plant {
    what: "product code of the driver's in a file the census skips",
    file: "admit.rs",
    text: "mod tests;",
    rule: "unread",
  },
];

/// Runs each tree's own base, which has to pass, and then each of its plants in it, which its own
/// rule and no other has to refuse, in its own file.
pub(crate) fn selftest() -> Result<usize, Vec<String>> {
  let mut problems = Vec::new();
  prove(Tree::Machine, BASE, 5, PLANTS, &mut problems);
  prove(Tree::Driver, DRIVER_BASE, 3, DRIVER_PLANTS, &mut problems);

  let uncalled = read(Tree::Machine, &planted(BASE, "connection.rs", None), 4);
  if !uncalled.findings.is_empty() {
    problems.push(format!("no caller at all: {:?}", uncalled.findings));
  }
  // What a plant puts on these is all that turns them red.
  let mut files = planted(BASE, "binding/mint.rs", None);
  files.push(("binding/mint.rs".to_owned(), Ok(mints!("", "").to_owned())));
  let bare = read(Tree::Machine, &files, 5);
  if !bare.findings.is_empty() {
    problems.push(format!("the mints in short: {:?}", bare.findings));
  }

  if problems.is_empty() {
    Ok(PLANTS.len() + DRIVER_PLANTS.len() + 6)
  } else {
    Err(problems)
  }
}

/// `base` without the file `without`, or with `plant` in it.
fn planted(
  base: &[(&str, &str)],
  without: &str,
  plant: Option<&Plant>,
) -> Vec<(String, Result<String, String>)> {
  let replaced = plant.map_or(without, |plant| plant.file);
  base
    .iter()
    .copied()
    .filter(|(file, _)| *file != replaced)
    .chain(plant.map(|plant| (plant.file, plant.text)))
    .map(|(file, text)| (file.to_owned(), Ok(text.to_owned())))
    .collect()
}

/// Runs `base`, whose files that are not tests are `floor`, and each of `plants` in it.
fn prove(
  tree: Tree,
  base: &[(&str, &str)],
  floor: usize,
  plants: &[Plant],
  problems: &mut Vec<String>,
) {
  let clean = read(tree, &planted(base, "", None), floor);
  if !clean.findings.is_empty() {
    problems.push(format!(
      "the {tree:?} without a plant: {:?}",
      clean.findings
    ));
  }
  let short = read(tree, &planted(base, "", None), floor + 1);
  if !matches!(&short.findings[..], [finding] if finding.rule == "unread") {
    problems.push(format!(
      "the {tree:?} under its floor: {:?}",
      short.findings
    ));
  }
  for plant in plants {
    let findings = read(tree, &planted(base, "", Some(plant)), floor).findings;
    let refused = |finding: &Finding| {
      finding.rule == plant.rule && plant.file.starts_with(file_of(&finding.location))
    };
    if findings.is_empty() || !findings.iter().all(refused) {
      problems.push(format!(
        "{}: expected `{}` alone, in {}, got {findings:?}",
        plant.what, plant.rule, plant.file
      ));
    }
  }
}
