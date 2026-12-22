//! What a node becomes against a type is decided here and nowhere else. The walk that makes rows
//! and the count that pays for them act on the answer, and read no raw kind of their own to decide
//! it: so a copy makes the rows its count said. A form added to the language is a variant of
//! `Class`, and every walk's `match` names it.
//!
//! It reports nothing, but for what stops the type a bare path names, which is said at the path. A
//! type a head names that cannot be built is an answer, `Stopped`.
//!
//! `leaf` owns what a leaf takes of a literal, and the evaluator what an operator gives: both walks
//! call each, and neither is asked what a node is.

use crate::graphqlx::{
  id::{DefId, MemberId, TyId},
  model::{DefKind, ModelBuilder, Shape},
  raw::{HeadName, RawHead, RawKind, RawTree, RawTypedObject},
  resolve::{AmbiguousConstant, ConstantLookup},
  types::Stop,
};

use super::{
  Base, Coercion, Collision, MapTypes, RequiredField, Why, expr::ExprTarget, forms::PathNames,
  reading::TreeRead,
};

/// A node and what it is read against: everything [`Coercion::classify`] decides from, but for the
/// walk's definition and the constants' values.
#[derive(Clone, Copy)]
pub(super) struct At {
  /// The node.
  pub(super) node: u32,
  /// The tree it is of, and what that is read under.
  pub(super) read: TreeRead,
  /// The type it is read against.
  pub(super) ty: Option<TyId>,
  /// What it may not be where it stands, whatever its type.
  pub(super) forbid: Forbid,
  /// Whether a type that names a type parameter is read by its shape: for a default made of empty
  /// lists, sets and maps alone, where it is written. Any other is kept as written there.
  pub(super) opens: bool,
}

/// What a value may not be where it stands, whatever its type.
#[derive(Clone, Copy)]
pub(super) enum Forbid {
  /// Nothing more than its type says.
  Nothing,
  /// `null`, for a field that is required or the one field of a OneOf input object's literal.
  Field(GivenField),
  /// `null`, under a type written with `!`, through an alias.
  NonNull,
}

impl Forbid {
  /// Whether it forbids nothing.
  const fn is_nothing(self) -> bool {
    match self {
      Self::Nothing => true,
      Self::Field(field) => !field.asks(),
      Self::NonNull => false,
    }
  }
}

/// The field an object literal gives a value for: [`Forbid::Field`]'s payload.
#[derive(Clone, Copy)]
pub(super) struct GivenField {
  /// The input object, or the object type.
  pub(super) def: DefId,
  /// The field.
  pub(super) field: MemberId,
  /// Whether the field is non-null where the value stands, and so asked for: never in a tree that
  /// leans on types' defaults, where no field is, and a `null` is refused by its own type.
  pub(super) non_null: bool,
  /// Whether it is the one field a literal of a OneOf input object sets.
  pub(super) alone: bool,
}

impl GivenField {
  /// Whether it may be refused a `null`: its value is asked whether it is one.
  const fn asks(self) -> bool {
    self.non_null || self.alone
  }
}

/// What a node is made against a type, told by the node's syntactic kind and the type, and by the
/// walk's definition for a type that names type parameters.
#[derive(Clone, Copy)]
pub(super) enum Class {
  /// The type can take no value, or there is none: one `Literal` row.
  NoValue,
  /// `null` against a nullable type: one `Null` row.
  Null,
  /// `null` against a non-null type, or against a type that names type parameters where every
  /// instantiation makes it non-null: one unresolved row.
  NotNull,
  /// A list against a list of this element: a `List` row, then each element against it.
  List(TyId),
  /// Any other node against a list of this element: a `List` row, then the same node against it.
  Lone(TyId),
  /// An object literal against `def`, an input object, or an object type where the tree leans on
  /// types' defaults, its fields' rows of the trees starting at `first`: an `Object` row, then each
  /// field it sets against the field's type.
  Object(ObjectClass),
  /// A set literal against a set of this element: a `Set` row, then each element against it.
  Set(TyId),
  /// A map literal against a map from this key to this value: a `Map` row, then each key against
  /// the key and each value against the value.
  Map(MapTypes),
  /// Any other node against a named type: one row, its kind told by what the type takes.
  Leaf(Base),
  /// An operator's application, at a type an expression is evaluated at or that takes none: one
  /// row, and its operands' rows when it is evaluated.
  Expr(Base),
  /// A path to this constant, where a value is read: the rows of the constant's value there.
  Constant(DefId),
  /// A path that two globs give a constant for: one unresolved row.
  Ambiguous(AmbiguousUse),
  /// A node that does not fit whatever it holds, as this says: one unresolved row.
  Unfit(Why),
  /// A value something else reported, one lowering did not read or a typed form whose type did not
  /// resolve: one unresolved row, and nothing said.
  Refused,
  /// A typed form of the type expected: no row. The node inside is read against that type.
  Ascribed(Ascribed),
  /// A value of an interface: a row for it, and what stands under it.
  Variant(Variant),
  /// A type that a head names, or whether one implements an interface, cannot be told here: one
  /// unresolved row.
  Stopped(Stop),
}

impl Class {
  /// How many rows the node itself is, whatever is under it.
  pub(super) const fn rows_here(&self) -> u32 {
    match self {
      Self::Ascribed(_) => 0,
      Self::Variant(Variant {
        under: Under::Fields(_),
        ..
      }) => 2,
      Self::Variant(_)
      | Self::NoValue
      | Self::Null
      | Self::NotNull
      | Self::List(_)
      | Self::Lone(_)
      | Self::Object(_)
      | Self::Set(_)
      | Self::Map(_)
      | Self::Leaf(_)
      | Self::Expr(_)
      | Self::Constant(_)
      | Self::Ambiguous(_)
      | Self::Unfit(_)
      | Self::Refused
      | Self::Stopped(_) => 1,
    }
  }
}

/// A typed form of the type expected: [`Class::Ascribed`]'s payload.
#[derive(Clone, Copy)]
pub(super) struct Ascribed {
  /// The node inside.
  pub(super) inner: u32,
  /// What that may not be where it stands.
  pub(super) forbid: Forbid,
}

/// A value of an interface: [`Class::Variant`]'s payload.
#[derive(Clone, Copy)]
pub(super) struct Variant {
  /// The object type that stands for the interface, nullable.
  pub(super) member: TyId,
  /// What stands under it.
  pub(super) under: Under,
}

/// What a value of an interface holds.
#[derive(Clone, Copy)]
pub(super) enum Under {
  /// `Impl`: nothing, and the type's own default is meant.
  Own,
  /// `Impl(…)`: this node, against the type.
  Value(u32),
  /// `Impl { … }`: the literal itself, against the type: a second row for the one node.
  Fields(ObjectClass),
}

/// An object type that stands for an interface.
#[derive(Clone, Copy)]
struct ObjectType {
  /// Its definition.
  def: DefId,
  /// The type, nullable.
  member: TyId,
}

/// A typed form: its head, and its fields' rows when it writes them.
#[derive(Clone, Copy)]
struct Form {
  /// The head's row.
  head: u32,
  /// The first of its fields' rows, for a typed object.
  fields: Option<u32>,
}

/// What an object literal is made against: [`Class::Object`]'s payload.
#[derive(Clone, Copy)]
pub(super) struct ObjectClass {
  /// The input object, or the object type.
  pub(super) def: DefId,
  /// The first of the trees of its fields' rows.
  pub(super) first: u32,
}

/// A path that two globs give a constant for: [`Class::Ambiguous`]'s payload.
#[derive(Clone, Copy)]
pub(super) struct AmbiguousUse {
  /// The path's row.
  pub(super) row: u32,
  /// The two globs.
  pub(super) constant: AmbiguousConstant,
}

impl Coercion<'_, '_, '_> {
  /// What the node of `at` becomes against its type. Every walk that makes, counts or evaluates a
  /// value acts on this answer, and reads no raw kind of its own to decide it.
  pub(super) fn classify(&mut self, at: At) -> Class {
    let At { node, read, ty, .. } = at;
    let Some(tree) = self.raw_tree(read) else {
      return Class::Refused;
    };
    if let Some(why) = self.forbidden(at) {
      return Class::Unfit(why);
    }
    // A custom scalar keeps a literal as it is written, and a block is no literal.
    if self.raw.is_block(node) && self.is_kept_scalar_ty(ty) {
      return Class::Unfit(Why::BlockForKept);
    }
    let kind = self.kind(node);
    let form = match kind {
      RawKind::Typed(head) => Some(Form { head, fields: None }),
      RawKind::TypedObject(row) => {
        let typed = self.raw.typed_objects.get(row as usize).copied();
        typed.map(|RawTypedObject { head, fields, .. }: RawTypedObject| Form {
          head,
          fields: Some(fields),
        })
      }
      _ => None,
    };
    if let Some(form) = form {
      return self.typed_form(at, tree, form);
    }
    // Asked before the type is taken apart, so that a list constant is not read as a lone value.
    if let RawKind::Path(row) = kind
      && self.constants.is_some()
      && let Some(ty) = ty.filter(|&ty: &TyId| self.takes_value(Some(ty), tree.leans))
    {
      match self.lookup_constant(row, tree) {
        ConstantLookup::Found(constant) => {
          return match self.collision(row, ty, constant) {
            Some(collision) => Class::Unfit(Why::Collision(collision)),
            None => Class::Constant(constant),
          };
        }
        ConstantLookup::Ambiguous(constant) => {
          return Class::Ambiguous(AmbiguousUse { row, constant });
        }
        ConstantLookup::NotConstant => {}
      }
    }
    if let Some(ty) = ty.filter(|&ty: &TyId| tree.leans && self.is_interface(ty))
      && !matches!(kind, RawKind::Refused)
    {
      return self.at_interface(kind, ty, tree);
    }
    match self.class_of(kind, ty, tree.leans, at.opens) {
      // What is read in one go is read where each head in it is known: at each instantiation.
      Class::Leaf(Base::Bytes) if self.is_open_under(node, read) => Class::NoValue,
      Class::Leaf(base)
        if ExprTarget::from_base(base).is_some()
          && matches!(kind, RawKind::Unary(_) | RawKind::Binary(_))
          && self.is_open_under(node, read) =>
      {
        Class::NoValue
      }
      Class::Leaf(base) if matches!(kind, RawKind::Unary(_) | RawKind::Binary(_)) => match base {
        Base::Kept => Class::Unfit(Why::BlockForKept),
        base => Class::Expr(base),
      },
      class => class,
    }
  }

  /// What the typed form `form` of `tree` becomes against its type: a type written before a value
  /// says what the value is, and converts nothing.
  fn typed_form(&mut self, at: At, tree: RawTree, form: Form) -> Class {
    let At {
      node,
      read,
      ty,
      forbid,
      ..
    } = at;
    // Where no value is taken a rule says what is wrong with the type, and nothing is added.
    let Some(ty) = ty.filter(|&ty: &TyId| {
      self.takes_value(Some(ty), tree.leans) || (tree.leans && self.is_union_value(ty))
    }) else {
      return Class::NoValue;
    };
    let Some(RawHead { names, .. }) = self.raw.heads.get(form.head as usize).copied() else {
      return Class::Refused;
    };
    let written = match names {
      HeadName::Type => match self.head_ty(form.head, read) {
        Ok(written) => written,
        Err(stop) => return Class::Stopped(stop),
      },
      HeadName::Constant | HeadName::Module | HeadName::Nothing => None,
    };
    if written.is_some_and(|written: TyId| !self.builder.ty_closed(written)) {
      debug_assert!(
        self.is_env_open(read),
        "a type that names a type parameter is read where nothing says what that is"
      );
      return Class::NoValue;
    }
    let same = written.filter(|&written: &TyId| self.same_type(written, ty));
    if let (Some(Shape::List(element)), None) = (self.builder.ty_shape(ty), same) {
      return Class::Lone(element);
    }
    if let Some(same) = same {
      return match form.fields {
        None => Class::Ascribed(Ascribed {
          inner: node.saturating_add(1),
          forbid: if self.builder.ty_non_null(same) && forbid.is_nothing() {
            Forbid::NonNull
          } else {
            forbid
          },
        }),
        Some(first) => match self.named_base(ty, tree.leans) {
          Some(Base::Object(def)) => Class::Object(ObjectClass { def, first }),
          Some(Base::Kept) => Class::Leaf(Base::Kept),
          _ => Class::Unfit(Why::Kind),
        },
      };
    }
    match names {
      HeadName::Constant | HeadName::Module => return Class::Unfit(Why::Head(form.head)),
      HeadName::Nothing => return Class::Unfit(Why::Nameless(form.head)),
      HeadName::Type => {}
    }
    // What did not resolve, or could not be built, was said where it is written.
    let Some(written) = written
      .filter(|&written: &TyId| !matches!(self.builder.ty_shape(written), Some(Shape::Unresolved)))
    else {
      return Class::Refused;
    };
    if self.is_union_value(ty) {
      return Class::Unfit(Why::NotYet);
    }
    if self.is_interface(ty) {
      match self.stands_for(written, ty) {
        Err(stop) => return Class::Stopped(stop),
        Ok(None) => {}
        Ok(Some(ObjectType { def, member })) => {
          return Class::Variant(Variant {
            member,
            under: match form.fields {
              None => Under::Value(node.saturating_add(1)),
              Some(first) => Under::Fields(ObjectClass { def, first }),
            },
          });
        }
      }
    }
    Class::Unfit(Why::Ascription(written))
  }

  /// What `kind`, a node of `tree` that is no typed form and names no constant, becomes against
  /// `ty`, an interface in a tree that leans on types' defaults: `null` by the type's `!`, and a
  /// path that names an object type that implements it that type's own default.
  fn at_interface(&mut self, kind: RawKind, ty: TyId, tree: RawTree) -> Class {
    let row = match kind {
      RawKind::Null if self.builder.ty_non_null(ty) => return Class::NotNull,
      RawKind::Null => return Class::Null,
      RawKind::Path(row) => row,
      _ => return Class::Unfit(Why::Kind),
    };
    // Under a bare type parameter the name may be right for another type argument, so one that is no
    // object type that implements this one is refused as a value that does not fit is, and nothing
    // is said at the name.
    if self.paths.is_bare(row) {
      let named = match self.silent_type(row, tree) {
        Ok(Some(named)) => named,
        Ok(None) => return Class::Unfit(Why::Kind),
        Err(stop) => return Class::Stopped(stop),
      };
      match self.stands_for(named.ty, ty) {
        Ok(Some(_)) => {}
        Ok(None) => return Class::Unfit(Why::Kind),
        Err(stop) => return Class::Stopped(stop),
      }
    }
    let named = match self.path_type(row, tree) {
      PathNames::Type(named) => named,
      PathNames::Other => return Class::Unfit(Why::Kind),
      PathNames::Refused => return Class::Refused,
      PathNames::Stopped(stop) => return Class::Stopped(stop),
    };
    match self.stands_for(named.ty, ty) {
      Ok(Some(ObjectType { member, .. })) => {
        self.list_path(row, tree, named);
        Class::Variant(Variant {
          member,
          under: Under::Own,
        })
      }
      Ok(None) => Class::Unfit(Why::Kind),
      Err(stop) => Class::Stopped(stop),
    }
  }

  /// `written`, when it is an object type that implements the interface `ty`.
  fn stands_for(&mut self, written: TyId, ty: TyId) -> Result<Option<ObjectType>, Stop> {
    let (Some(Shape::Named(def)), Some(Shape::Named(interface))) =
      (self.builder.ty_shape(written), self.builder.ty_shape(ty))
    else {
      return Ok(None);
    };
    if self.builder.def_kind(def) != Some(DefKind::Object) {
      return Ok(None);
    }
    let member = self.nullable(written, def);
    let interface = self.nullable(ty, interface);
    Ok(
      self
        .implements(member, interface)?
        .then_some(ObjectType { def, member }),
    )
  }

  /// Whether `ty` is a closed interface type.
  fn is_interface(&self, ty: TyId) -> bool {
    self.builder.ty_closed(ty)
      && matches!(
        self.builder.ty_shape(ty),
        Some(Shape::Named(def)) if self.builder.def_kind(def) == Some(DefKind::Interface)
      )
  }

  /// Whether `ty` is a closed union type, or a list of them, whose values have no meaning yet.
  fn is_union_value(&self, ty: TyId) -> bool {
    if !self.builder.ty_closed(ty) {
      return false;
    }
    let mut ty = ty;
    while let Some(Shape::List(element)) = self.builder.ty_shape(ty) {
      if element == ty {
        return false;
      }
      ty = element;
    }
    matches!(
      self.builder.ty_shape(ty),
      Some(Shape::Named(def)) if self.builder.def_kind(def) == Some(DefKind::Union)
    )
  }

  /// What the closed type `ty` takes when it is a named one, in a tree that leans on types'
  /// defaults when `leans`.
  fn named_base(&self, ty: TyId, leans: bool) -> Option<Base> {
    match self.builder.ty_shape(ty) {
      Some(Shape::Named(def)) => self.base(def, ty, leans),
      _ => None,
    }
  }

  /// Why the node of `at` may not stand where it does, when what it is given for forbids `null`
  /// and it reads as one.
  fn forbidden(&self, at: At) -> Option<Why> {
    let given = match at.forbid {
      Forbid::Nothing => return None,
      Forbid::NonNull => return self.reads_as_null(at).then_some(Why::Null),
      Forbid::Field(given) => given,
    };
    let GivenField {
      def,
      field,
      non_null,
      alone,
    } = given;
    if !given.asks() || !self.reads_as_null(at) {
      return None;
    }
    // A field with a default is not required, whatever its type.
    if non_null && !self.raw.defaults.contains_key(&field) {
      return Some(Why::Required(RequiredField { def, field }));
    }
    alone.then_some(Why::OneOfNull(def))
  }

  /// Whether the node of `at` reads as `null`: the literal, in a block or not, or a path to a
  /// constant whose value is `null`, but for one refused for sharing its name with a value of the
  /// enum expected.
  pub(super) fn reads_as_null(&self, at: At) -> bool {
    match self.kind(at.node) {
      RawKind::Null => true,
      RawKind::Path(_) => self
        .names_for_null(at)
        .is_some_and(|constant: DefId| self.constant_is_null(constant)),
      _ => false,
    }
  }

  /// The constant whose value [`reads_as_null`](Self::reads_as_null) reads for the node of `at`:
  /// the node is a path; its type is closed, or there is none; the name is found, and is not
  /// ambiguous; and it does not collide with a value of the enum expected.
  fn names_for_null(&self, at: At) -> Option<DefId> {
    let RawKind::Path(row) = self.kind(at.node) else {
      return None;
    };
    if at.ty.is_some_and(|ty: TyId| !self.builder.ty_closed(ty)) {
      return None;
    }
    let ConstantLookup::Found(constant) = self.lookup_constant(row, self.raw_tree(at.read)?) else {
      return None;
    };
    at.ty
      .is_none_or(|ty: TyId| self.collision(row, ty, constant).is_none())
      .then_some(constant)
  }

  /// The constant [`classify`](Self::classify) asks whether it is `null` for the node of `at`: the
  /// one [`reads_as_null`](Self::reads_as_null) reads, when the node stands for a field that is
  /// non-null or alone, or under a type written with `!`, which is when
  /// [`forbidden`](Self::forbidden) asks. Its value must be known first.
  pub(super) fn asked_for_null(&self, at: At) -> Option<DefId> {
    match at.forbid {
      Forbid::Field(field) if field.asks() => self.names_for_null(at),
      Forbid::NonNull => self.names_for_null(at),
      Forbid::Field(_) | Forbid::Nothing => None,
    }
  }

  /// What `kind`, of a tree that leans on types' defaults when `leans`, is made against `ty`, told
  /// by the three and, for a type that names type parameters, by the walk's definition: no literal
  /// is read. When `opens`, such a type is read by its shape, as any other is.
  fn class_of(&self, kind: RawKind, ty: Option<TyId>, leans: bool, opens: bool) -> Class {
    // Asked before the type, so that no type that keeps a literal as written keeps the text of a
    // value lowering refused whole. A refused node nested in a list a custom scalar keeps whole is
    // never asked about: the list's text is kept with it, a suffixed integer of an unavailable
    // width among it. One nested in a list a `bytes` value reads is met by that reading, unasked,
    // and `reported_by_lowering` keeps its refusal silent.
    if matches!(kind, RawKind::Refused) {
      return Class::Refused;
    }
    let Some(ty) = ty else {
      return Class::NoValue;
    };
    let builder: &ModelBuilder = &*self.builder;
    if !opens && !builder.ty_closed(ty) {
      // Only an instantiation can judge a value of a type that names type parameters, but a whole
      // `null` fits none where every one of them makes the type non-null, as `never_null` says:
      // written or copied, it is one unresolved row, refused where it is written.
      //
      // `never_null` reads the walk's definition, `self.owner`, through `forced`, so a class here
      // is told by the kind, the type and that definition. The counts and verdicts kept by tree
      // and type alone hold all the same under the current scoping: a type that names a
      // definition's parameter is met only while the walk is in that definition; the check at
      // each instantiation reads closed types alone; and no member is written with a
      // collection's parameter, a scalar having no member.
      let never = matches!(kind, RawKind::Null) && self.never_null(ty);
      return if never {
        Class::NotNull
      } else {
        Class::NoValue
      };
    }
    let class = match builder.ty_shape(ty) {
      // Asked before `null` is: nothing written there has a meaning yet.
      Some(Shape::Named(def)) if leans && builder.def_kind(def) == Some(DefKind::Union) => {
        return Class::Unfit(Why::NotYet);
      }
      Some(Shape::Named(def)) => match (self.base(def, ty, leans), kind) {
        (Some(Base::Object(def)), RawKind::Object(first)) => {
          Class::Object(ObjectClass { def, first })
        }
        (Some(Base::Set(element)), RawKind::Set) => Class::Set(element),
        (Some(Base::Map(types)), RawKind::Map) => Class::Map(types),
        // An extern collection under the switch keeps any literal but a collection literal as
        // written: `null` is told below, as for every class, and the other collection's literal
        // falls to the next arm and stays refused. It follows the two arms that take a
        // collection's own literal, so that those are never kept as written.
        (Some(Base::Set(_) | Base::Map(_)), _)
          if !matches!(kind, RawKind::Set | RawKind::Map)
            && self.as_written.binary_search(&def).is_ok() =>
        {
          Class::Leaf(Base::Kept)
        }
        (Some(base), _) => Class::Leaf(base),
        (None, _) => return Class::NoValue,
      },
      Some(Shape::List(element)) => match kind {
        RawKind::List => Class::List(element),
        _ => Class::Lone(element),
      },
      Some(Shape::Param(_) | Shape::Unresolved) | None => return Class::NoValue,
    };
    if matches!(kind, RawKind::Null) {
      return if builder.ty_non_null(ty) {
        Class::NotNull
      } else {
        Class::Null
      };
    }
    class
  }

  /// Whether `ty` is a custom scalar (not a collection, primitive, `string`, `id`, `bytes`,
  /// `NonZero`, or `TypeRef`) that keeps literals as written and takes no `const { … }` block,
  /// whatever its type arguments are.
  pub(super) fn is_kept_scalar_ty(&self, ty: Option<TyId>) -> bool {
    let Some(ty) = ty else {
      return false;
    };
    matches!(
      self.builder.ty_shape(ty),
      Some(Shape::Named(def)) if matches!(self.base(def, ty, false), Some(Base::Kept))
    )
  }

  /// Whether `ty` is a closed type whose innermost non-list type can take a value, in a tree that
  /// leans on types' defaults when `leans`.
  pub(super) fn takes_value(&self, ty: Option<TyId>, leans: bool) -> bool {
    let Some(mut ty) = ty else {
      return false;
    };
    let builder: &ModelBuilder = &*self.builder;
    if !builder.ty_closed(ty) {
      return false;
    }
    loop {
      match builder.ty_shape(ty) {
        Some(Shape::List(element)) => {
          if element == ty {
            return false;
          }
          ty = element;
        }
        Some(Shape::Named(def)) => return self.base(def, ty, leans).is_some(),
        Some(Shape::Param(_) | Shape::Unresolved) | None => return false,
      }
    }
  }

  /// The value of the enum `ty` expects, its lists taken off, that shares its name with
  /// `constant`, as the path at `row` names it: its last segment, whatever root and segments stand
  /// before it, since a constant used against an enum may share its name with none of the enum's
  /// values. A name `use … as` gives is the one written, and so the one compared.
  fn collision(&self, row: u32, ty: TyId, constant: DefId) -> Option<Collision> {
    let path = self.raw.paths.get(row as usize).copied()?;
    let &(name, _) = self.raw.path_segments(path).last()?;
    let builder: &ModelBuilder = &*self.builder;
    let mut inner = ty;
    loop {
      match builder.ty_shape(inner) {
        Some(Shape::List(element)) => {
          if element == inner {
            return None;
          }
          inner = element;
        }
        Some(Shape::Named(def)) => {
          if builder.def_kind(def) != Some(DefKind::Enum) {
            return None;
          }
          let &member = self.members.get(&(def, name))?;
          return Some(Collision {
            constant,
            of: def,
            member,
          });
        }
        _ => return None,
      }
    }
  }
}

#[cfg(test)]
mod tests;
