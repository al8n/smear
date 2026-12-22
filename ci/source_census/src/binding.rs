//! Enforces what `graphql-http-proto`'s principal binding rests on and its types cannot say.
//!
//! # Why a census rather than a type
//!
//! `binding` makes "this operation runs under its own principal, class and schema" a fact of
//! construction: each value between the question and the open operation has private fields, and is
//! made in one place out of the value before it. Four facts that argument needs are about the code
//! around the module, where its private fields say nothing:
//!
//! - **One session.** `Session`, `OpRequest` and `Owned` are public types of `graphql-proto`, so
//!   any module could open a second session beside the connection's, with operation ids of its own.
//!   They are named only in [`BINDING_FILES`], apart from [`EXEMPT`].
//! - **No answer made up.** `Authorized` has public fields, because the application fills it in.
//!   The machine builds none.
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
//! says whether one is built, called or only mentioned.
//!
//! What the walk does not read is refused as well: a file that does not parse, an `include!`, a
//! `#[path]`, and a `mod tests;` that is not test-only, since the walk skips the files of that
//! name. What stays outside is a name no file spells, which takes a procedural macro to write.
//!
//! [`selftest`] plants one case for each of these in a tree that passes without it.

use std::{collections::BTreeMap, fs, mem, path::Path};

use proc_macro2::{TokenStream, TokenTree};
use syn::{
  Attribute, ExprPath, ExprStruct, Ident, ImplItem, ImplItemType, Item, ItemImpl, ItemMod,
  ItemType, Macro, TraitItem, Type, UseRename,
  ext::IdentExt as _,
  spanned::Spanned as _,
  visit::{self, Visit},
};

use crate::hold::{collect_rs_files, impl_item_attrs, is_cfg_test, item_attrs, trait_item_attrs};

/// The directory the census reads.
const ROOT: &str = "graphql-http-proto/src";

/// Fewer files than this under [`ROOT`], tests aside, and the census is looking at the wrong tree.
const FILE_FLOOR: usize = 10;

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

/// What the rules above watch. Each is declared once, under `binding`, or a rule watches nothing.
const DECLARED: &[&str] = &[
  "struct Authorized",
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

/// What one run of the binding census read and decided.
#[derive(Debug, Default)]
pub(crate) struct Report {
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

/// Reads the machine's crate under `repository`.
pub(crate) fn detect(repository: &Path) -> Report {
  let root = repository.join(ROOT);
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
    files.push((ROOT.to_owned(), Err(error.to_string())));
  }
  read(&files, FILE_FLOOR)
}

/// Reads a tree given as each file's path under its root, and its text or why there is none.
fn read(files: &[(String, Result<String, String>)], floor: usize) -> Report {
  let mut report = Report::default();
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
          file,
          inside: in_binding(file),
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
  println!("read: {} files", report.files_read);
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
    println!("binding-census OK: {} files", report.files_read);
  }
  report.findings.is_empty()
}

impl Report {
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
        ROOT.to_owned(),
        format!("{read} files were read, and the tree has at least {floor}"),
      );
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
    let watched = one_of(BINDING_NAMES, name).is_some()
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
    if module.attrs.iter().any(is_moved) {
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

  fn tokens(&mut self, tokens: TokenStream) {
    for token in tokens {
      match token {
        TokenTree::Group(group) => self.tokens(group.stream()),
        TokenTree::Ident(ident) => {
          let name = plain(&ident);
          let line = line_of(&ident);
          if let Some(name) = one_of(SESSION_TYPES, &name) {
            self.session_type(name, line);
          } else if one_of(BINDING_NAMES, &name).is_some() {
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
    if to == "Connection" || one_of(BINDING_NAMES, &to).is_some() {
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
      Some("Authorized") => self.refuse(
        "answer",
        line,
        "an `Authorized` is built here, and only the application builds one".to_owned(),
      ),
      Some("Ops") if !self.inside || self.owner() != OPS_NEW => self.refuse(
        "ops",
        line,
        format!("an `Ops` is written out here, and only `{OPS_NEW}` does that"),
      ),
      _ => {}
    }
    visit::visit_expr_struct(self, literal);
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
      match plain(name).as_str() {
        "authenticated" => self.redeemed(line),
        "new" => {
          let of = names
            .next()
            .map(plain)
            .or_else(|| node.qself.as_ref().and_then(|qself| named(&qself.ty)));
          if self.meant(of).as_deref() == Some("Ops") {
            self.built(line);
          }
        }
        _ => {}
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

/// Whether an attribute of a `mod` can say which file it is.
fn is_moved(attribute: &Attribute) -> bool {
  let path = attribute.path();
  path.is_ident("path")
    || (path.is_ident("cfg_attr")
      && attribute
        .meta
        .require_list()
        .is_ok_and(|list| list.tokens.to_string().contains("path")))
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
      let answer = Authorized { principal: Name("ada"), expires: None };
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
      Authorized { principal: Name("ada"), expires: None }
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

/// Runs [`BASE`], which has to pass, and then each of [`PLANTS`] in it, which its own rule and no
/// other has to refuse, in its own file.
pub(crate) fn selftest() -> Result<usize, Vec<String>> {
  let tree = |without: &str, plant: Option<&Plant>| -> Vec<(String, Result<String, String>)> {
    let replaced = plant.map_or(without, |plant| plant.file);
    BASE
      .iter()
      .copied()
      .filter(|(file, _)| *file != replaced)
      .chain(plant.map(|plant| (plant.file, plant.text)))
      .map(|(file, text)| (file.to_owned(), Ok(text.to_owned())))
      .collect()
  };
  let mut problems = Vec::new();

  let base = read(&tree("", None), 5);
  if !base.findings.is_empty() {
    problems.push(format!("the tree without a plant: {:?}", base.findings));
  }
  let uncalled = read(&tree("connection.rs", None), 4);
  if !uncalled.findings.is_empty() {
    problems.push(format!("no caller at all: {:?}", uncalled.findings));
  }
  let short = read(&tree("", None), 6);
  if !matches!(&short.findings[..], [finding] if finding.rule == "unread") {
    problems.push(format!("a tree under the floor: {:?}", short.findings));
  }

  for plant in PLANTS {
    let findings = read(&tree("", Some(plant)), 5).findings;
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

  if problems.is_empty() {
    Ok(PLANTS.len() + 3)
  } else {
    Err(problems)
  }
}
