//! What a node becomes against a type is decided here and nowhere else. The walk that makes rows
//! and the count that pays for them act on the answer, and read no raw kind of their own to decide
//! it: so a copy makes the rows its count said. A form added to the language is a variant of
//! `Class`, and every walk's `match` names it.
//!
//! It reports nothing, but for what stops the type a bare path names, which is said at the path. A
//! type a head names that cannot be built is an answer, `Stopped`; so is a union that could not be
//! flattened within the budget.
//!
//! A node against a union is of the member chosen for it, which the `choice` module finds and
//! keeps. Until it does, the answer is `Waits`, and whoever asked has it made and asks again.
//!
//! `leaf` owns what a leaf takes of a literal, and the evaluator what an operator gives: both walks
//! call each, and neither is asked what a node is.

use crate::graphqlx::{
  id::{DefId, MemberId, TyId},
  model::{DefKind, Shape},
  raw::{HeadName, RawHead, RawKind, RawPath, RawTree, RawTypedObject},
  resolve::{AmbiguousConstant, ConstantLookup, Root},
  types::{
    Stop,
    unions::{FlatMember, FlatPlace},
  },
};

use super::{
  Base, Coercion, Collision, MapTypes, RequiredField, Why,
  choice::{Choice, ChoiceKey, Fitting, NameTie, Tie},
  expr::ExprTarget,
  forms::{NamedType, PathNames, Wanting},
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
  /// Whether its head was read already, and is not asked again: it is then the object literal it
  /// writes. So the member that a union's choice gives a node takes what the head said, and is not
  /// asked whether it is the union.
  pub(super) headed: bool,
  /// Whether a union's choice asks, of the node or of one it holds, for a member that is only
  /// tried: a path is asked in silence, and nothing is said, kept or listed for it.
  pub(super) trial: bool,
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
  /// A value of a union or of an interface: a row for each step down to its member, and what stands
  /// under them.
  Variant(Variant),
  /// What it is turns on this choice of a union's member, which is not made yet.
  Waits(ChoiceKey),
  /// A type that a head names, or whether one implements an interface, cannot be told here: one
  /// unresolved row.
  Stopped(Stop),
}

impl Class {
  /// How many rows the node itself is, whatever is under it.
  pub(super) const fn rows_here(&self) -> u32 {
    match self {
      Self::Ascribed(_) | Self::Waits(_) => 0,
      Self::Variant(Variant { way, under, .. }) => {
        let held = match under {
          Under::Fields(_) => 1,
          Under::Own | Under::Value(_) | Under::Same => 0,
        };
        way.rows().saturating_add(held)
      }
      Self::NoValue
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

/// A value of a union or of an interface: [`Class::Variant`]'s payload.
#[derive(Clone, Copy)]
pub(super) struct Variant {
  /// The way down to the member.
  pub(super) way: Way,
  /// The member at its end, nullable: a union's, a union among them, or the object type that stands
  /// for an interface.
  pub(super) member: TyId,
  /// What stands under it.
  pub(super) under: Under,
}

/// The rows over a member: a union's steps down to it, and then an object type for an interface.
#[derive(Clone, Copy)]
pub(super) struct Way {
  /// The last of the union's steps, of `Types::flat_way`; `None` where no union is expected.
  pub(super) last: Option<u32>,
  /// How many steps there are.
  pub(super) steps: u32,
  /// The object type, nullable, that stands for the interface at their end, or for the one
  /// expected.
  pub(super) implements: Option<TyId>,
}

impl Way {
  /// How many rows it is.
  const fn rows(self) -> u32 {
    self
      .steps
      .saturating_add(if self.implements.is_some() { 1 } else { 0 })
  }
}

/// What a value of a union or of an interface holds.
#[derive(Clone, Copy)]
pub(super) enum Under {
  /// `Impl`: nothing, and the type's own default is meant.
  Own,
  /// `Impl(…)`: this node, against the type.
  Value(u32),
  /// `Impl { … }`, for an interface alone: the literal itself, against the type: a second row for
  /// the one node.
  Fields(ObjectClass),
  /// The node itself, against the member's non-null type, its head read.
  Same,
}

/// Where a type that is written stands in a union.
#[derive(Clone, Copy)]
pub(super) enum Stand {
  /// Nowhere.
  Nowhere,
  /// At the end of this way: it is the member there, or implements it.
  At(StandAt),
  /// More than one interface among the members takes it: the first, of `Choices::tied`.
  Tie(u32),
}

/// Where a type stands in a union: [`Stand::At`]'s payload.
#[derive(Clone, Copy)]
pub(super) struct StandAt {
  /// The way down to it.
  way: Way,
  /// The type, nullable.
  member: TyId,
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
    self.classified(at).unwrap_or_else(Class::Stopped)
  }

  /// What [`classify`](Self::classify) answers, or what stopped the asking.
  fn classified(&mut self, at: At) -> Result<Class, Stop> {
    let At {
      node,
      read,
      ty,
      headed,
      trial,
      ..
    } = at;
    let Some(tree) = self.raw_tree(read) else {
      return Ok(Class::Refused);
    };
    if let Some(why) = self.forbidden(at)? {
      return Ok(Class::Unfit(why));
    }
    // A custom scalar keeps a literal as it is written, and a block is no literal.
    if self.raw.is_block(node) && self.is_kept_scalar_ty(ty) {
      return Ok(Class::Unfit(Why::BlockForKept));
    }
    let mut kind = self.kind(node);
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
    match form {
      Some(Form {
        fields: Some(first),
        ..
      }) if headed => kind = RawKind::Object(first),
      Some(form) => {
        debug_assert!(
          !headed,
          "a member is chosen for a typed object's literal, and for no other typed form"
        );
        return self.typed_form(at, tree, form);
      }
      None => {}
    }
    // Asked before the type is taken apart, so that a list constant is not read as a lone value.
    if let RawKind::Path(row) = kind
      && self.constants.is_some()
      && let Some(ty) = ty
      && self.takes_value(Some(ty), tree.leans)?
    {
      match self.lookup_constant(row, tree) {
        ConstantLookup::Found(constant) => {
          return Ok(match self.collision(row, ty, constant)? {
            Some(collision) => Class::Unfit(Why::Collision(collision)),
            None => Class::Constant(constant),
          });
        }
        ConstantLookup::Ambiguous(constant) => {
          return Ok(Class::Ambiguous(AmbiguousUse { row, constant }));
        }
        ConstantLookup::NotConstant => {}
      }
    }
    if let Some(ty) = ty
      && !matches!(kind, RawKind::Refused)
    {
      if tree.leans && self.is_interface(ty) {
        return self.at_interface(at, kind, ty, tree);
      }
      if self.is_union(ty) {
        return self.at_union(at, kind, ty, tree);
      }
    }
    Ok(match self.class_of(kind, ty, tree.leans, at.opens)? {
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
    })
  }

  /// What the typed form `form` of `tree` becomes against its type: a type written before a value
  /// says what the value is, and converts nothing.
  fn typed_form(&mut self, at: At, tree: RawTree, form: Form) -> Result<Class, Stop> {
    let At {
      node,
      read,
      ty,
      forbid,
      ..
    } = at;
    // Where no value is taken a rule says what is wrong with the type, and nothing is added.
    let Some(ty) = ty else {
      return Ok(Class::NoValue);
    };
    if !self.takes_value(Some(ty), tree.leans)? {
      return Ok(Class::NoValue);
    }
    let Some(RawHead { names, .. }) = self.raw.heads.get(form.head as usize).copied() else {
      return Ok(Class::Refused);
    };
    let written = match names {
      HeadName::Type => self.head_ty(form.head, read)?,
      HeadName::Constant | HeadName::Module | HeadName::Nothing => None,
    };
    if written.is_some_and(|written: TyId| !self.builder.ty_closed(written)) {
      debug_assert!(
        self.is_env_open(read),
        "a type that names a type parameter is read where nothing says what that is"
      );
      return Ok(Class::NoValue);
    }
    let same = written.filter(|&written: &TyId| self.same_type(written, ty));
    if let (Some(Shape::List(element)), None) = (self.builder.ty_shape(ty), same) {
      return Ok(Class::Lone(element));
    }
    if let Some(same) = same {
      return Ok(match form.fields {
        None => Class::Ascribed(Ascribed {
          inner: node.saturating_add(1),
          forbid: if self.builder.ty_non_null(same) && forbid.is_nothing() {
            Forbid::NonNull
          } else {
            forbid
          },
        }),
        Some(first) => match self.named_base(ty, tree.leans)? {
          Some(Base::Object(def)) => Class::Object(ObjectClass { def, first }),
          Some(Base::Kept) => Class::Leaf(Base::Kept),
          // No node is inside to hand on: the literal's own member is chosen.
          Some(Base::Union) => self.chosen(node, ty, read),
          _ => Class::Unfit(Why::Kind),
        },
      });
    }
    match names {
      HeadName::Constant | HeadName::Module => return Ok(Class::Unfit(Why::Head(form.head))),
      HeadName::Nothing => return Ok(Class::Unfit(Why::Nameless(form.head))),
      HeadName::Type => {}
    }
    // What did not resolve, or could not be built, was said where it is written.
    let Some(written) = written
      .filter(|&written: &TyId| !matches!(self.builder.ty_shape(written), Some(Shape::Unresolved)))
    else {
      return Ok(Class::Refused);
    };
    if self.is_union(ty) {
      return Ok(match self.stands_in(written, ty)? {
        Stand::Nowhere => Class::Unfit(Why::Ascription(written)),
        Stand::Tie(first) => Class::Unfit(Why::Tie(Tie {
          union: ty,
          first,
          exact: true,
        })),
        Stand::At(StandAt { way, member }) => Class::Variant(Variant {
          way,
          member,
          under: match form.fields {
            None => Under::Value(node.saturating_add(1)),
            Some(_) => Under::Same,
          },
        }),
      });
    }
    if self.is_interface(ty)
      && let Some(ObjectType { def, member }) = self.stands_for(written, ty)?
    {
      return Ok(Class::Variant(Variant {
        way: Way {
          last: None,
          steps: 0,
          implements: Some(member),
        },
        member,
        under: match form.fields {
          None => Under::Value(node.saturating_add(1)),
          Some(first) => Under::Fields(ObjectClass { def, first }),
        },
      }));
    }
    Ok(Class::Unfit(Why::Ascription(written)))
  }

  /// What `kind`, a node of `tree` that is no typed form and names no constant, becomes against
  /// `ty`, an interface in a tree that leans on types' defaults: `null` by the type's `!`, and a
  /// path that names an object type that implements it that type's own default.
  ///
  /// In a `trial` the path is asked in silence. What names no type that stands for the interface is
  /// then no value of it, whatever else is wrong with it: the next member is tried, and what is
  /// wrong is said where the value is made.
  ///
  /// The bare name of a type parameter is the argument given for it: the parameter's own
  /// instantiation makes that type, so nothing is listed.
  fn at_interface(
    &mut self,
    at: At,
    kind: RawKind,
    ty: TyId,
    tree: RawTree,
  ) -> Result<Class, Stop> {
    let At {
      node, read, trial, ..
    } = at;
    let row = match kind {
      RawKind::Null if self.builder.ty_non_null(ty) => return Ok(Class::NotNull),
      RawKind::Null => return Ok(Class::Null),
      RawKind::Path(row) => row,
      _ => return Ok(Class::Unfit(Why::Kind)),
    };
    if let Some(argument) = self.path_argument(node, read) {
      if !self.builder.ty_closed(argument) {
        return Ok(Class::NoValue);
      }
      return Ok(match self.stands_for(argument, ty)? {
        Some(ObjectType { member, .. }) => Class::Variant(Variant {
          way: Way {
            last: None,
            steps: 0,
            implements: Some(member),
          },
          member,
          under: Under::Own,
        }),
        None => Class::Unfit(Why::Kind),
      });
    }
    let named = if trial {
      match self.silent_type(row, tree)? {
        Some(named) => named,
        None => return Ok(Class::Unfit(Why::Kind)),
      }
    } else {
      // Under a bare type parameter the name may be right for another type argument, so one that is
      // no object type that implements this one is refused as a value that does not fit is, and
      // nothing is said at the name.
      if self.paths.is_bare(row) {
        let stands = match self.silent_type(row, tree)? {
          Some(named) => self.stands_for(named.ty, ty)?.is_some(),
          None => false,
        };
        if !stands {
          return Ok(Class::Unfit(Why::Kind));
        }
      }
      match self.path_type(row, tree, Wanting::Object) {
        PathNames::Type(named) => named,
        PathNames::Other => return Ok(Class::Unfit(Why::Kind)),
        PathNames::Refused => return Ok(Class::Refused),
        PathNames::Stopped(stop) => return Err(stop),
      }
    };
    let Some(ObjectType { member, .. }) = self.stands_for(named.ty, ty)? else {
      return Ok(Class::Unfit(Why::Kind));
    };
    if !trial {
      self.list_path(row, tree, named);
    }
    Ok(Class::Variant(Variant {
      way: Way {
        last: None,
        steps: 0,
        implements: Some(member),
      },
      member,
      under: Under::Own,
    }))
  }

  /// What the node of `at`, of the kind `kind` in `tree`, that is no typed form and names no
  /// constant, becomes against `ty`, a union: `null` by the type's `!`; a path that names a member,
  /// where the tree leans on types' defaults, that member's own default; and any other node a value
  /// of the member chosen for it.
  fn at_union(&mut self, at: At, kind: RawKind, ty: TyId, tree: RawTree) -> Result<Class, Stop> {
    if self.named_base(ty, tree.leans)?.is_none() {
      return Ok(Class::NoValue);
    }
    match kind {
      RawKind::Null if self.builder.ty_non_null(ty) => return Ok(Class::NotNull),
      RawKind::Null => return Ok(Class::Null),
      RawKind::Path(row) if tree.leans => {
        if let Some(class) = self.member_named(at, row, ty, tree)? {
          return Ok(class);
        }
      }
      _ => {}
    }
    Ok(self.chosen(at.node, ty, at.read))
  }

  /// What the path at `row` of `tree`, which leans on types' defaults, becomes when it names a
  /// member of the union `ty`, or an object type that stands for one: that type's own default.
  /// `None` when it names none. It may be an enum's value instead, so it is asked in silence, and
  /// read as a type aloud once it is known to be one, but in a `trial`, which says nothing. The
  /// bare name of both a member and a value of a member enum is a tie.
  ///
  /// The bare name of a type parameter is the argument given for it, whose instantiation makes it.
  fn member_named(
    &mut self,
    at: At,
    row: u32,
    ty: TyId,
    tree: RawTree,
  ) -> Result<Option<Class>, Stop> {
    let argument = self.path_argument(at.node, at.read);
    let named = match argument {
      Some(argument) if !self.builder.ty_closed(argument) => return Ok(Some(Class::NoValue)),
      Some(_) => None,
      None => self.silent_type(row, tree)?,
    };
    let Some(written) = argument.or(named.map(|named: NamedType| named.ty)) else {
      return Ok(None);
    };
    let StandAt { way, member } = match self.stands_in(written, ty)? {
      Stand::Nowhere => return Ok(None),
      Stand::Tie(first) => {
        return Ok(Some(Class::Unfit(Why::Tie(Tie {
          union: ty,
          first,
          exact: true,
        }))));
      }
      Stand::At(stands) => stands,
    };
    let bare = self
      .raw
      .paths
      .get(row as usize)
      .copied()
      .filter(|path: &RawPath| matches!(path.root, Root::Relative))
      .and_then(|path: RawPath| match self.raw.path_segments(path) {
        &[(name, _)] => Some(name),
        _ => None,
      });
    if let Some(name) = bare
      && let Some((of, _)) = self.enum_in(ty, name)?
    {
      return Ok(Some(Class::Unfit(Why::NameTie(NameTie {
        union: ty,
        member,
        of,
        name,
      }))));
    }
    if let Some(named) = named
      && !at.trial
    {
      match self.path_type(row, tree, Wanting::Member) {
        PathNames::Refused => return Ok(Some(Class::Refused)),
        PathNames::Stopped(stop) => return Err(stop),
        PathNames::Type(_) | PathNames::Other => self.list_path(row, tree, named),
      }
    }
    Ok(Some(Class::Variant(Variant {
      way,
      member,
      under: Under::Own,
    })))
  }

  /// What `node`, as `read` reads it, becomes against the union `ty` by the member chosen for it:
  /// what it waits for, while none is.
  fn chosen(&mut self, node: u32, ty: TyId, read: TreeRead) -> Class {
    // A head under it, or a name, that is not known yet may say the member: it is chosen at each
    // instantiation.
    if self.is_unknown_under(node, read) {
      return Class::NoValue;
    }
    let key = self.choice_key(node, ty, read);
    let Some(choice) = self.kept_choice(key) else {
      return Class::Waits(key);
    };
    match choice {
      Choice::Member { at, .. } => match self.member_at(ty, at) {
        Ok(Some(FlatMember { ty: member, way })) => Class::Variant(Variant {
          way: self.way_to(way),
          member,
          under: Under::Same,
        }),
        Ok(None) => Class::Refused,
        Err(stop) => Class::Stopped(stop),
      },
      Choice::Tie { first, exact } => Class::Unfit(Why::Tie(Tie {
        union: ty,
        first,
        exact,
      })),
      Choice::No => Class::Unfit(Why::NoMember(ty)),
      Choice::Disagree(disagree) => Class::Unfit(Why::Disagree(disagree)),
      Choice::Collides(collides) => Class::Unfit(Why::Collides(collides)),
      Choice::Silent => Class::Refused,
      Choice::Stopped(stop) => Class::Stopped(stop),
    }
  }

  /// The way whose last step is `last`.
  fn way_to(&self, last: u32) -> Way {
    Way {
      last: Some(last),
      steps: self.types.flat_steps(last),
      implements: None,
    }
  }

  /// Where the type `written` stands in the union `ty`: it is a member of it, or a union among
  /// them; or it is an object type that declares an interface that is one, which is asked of each
  /// such interface, a step each, the first time, and kept.
  pub(super) fn stands_in(&mut self, written: TyId, ty: TyId) -> Result<Stand, Stop> {
    let written = self.builder.intern_nullness(written, false);
    let union = self.builder.intern_nullness(ty, false);
    let flat = self.flat(union)?;
    match self.types.flat_place(flat, written) {
      Some(FlatPlace::Member(at)) => {
        let member = self.types.flat_members(flat).get(at as usize).copied();
        return Ok(member.map_or(Stand::Nowhere, |member: FlatMember| self.stands_as(member)));
      }
      Some(FlatPlace::Union(at)) => {
        let member = self.types.flat_unions(flat).get(at as usize).copied();
        return Ok(member.map_or(Stand::Nowhere, |member: FlatMember| self.stands_as(member)));
      }
      None => {}
    }
    let Some(Shape::Named(def)) = self.builder.ty_shape(written) else {
      return Ok(Stand::Nowhere);
    };
    if self.builder.def_kind(def) != Some(DefKind::Object) {
      return Ok(Stand::Nowhere);
    }
    if let Some(&kept) = self.choices.stands.get(&(union, written)) {
      return Ok(kept);
    }
    let mut found = Fitting::None;
    let mut at: usize = 0;
    while let Some(&interface) = self.types.flat_interfaces(flat).get(at) {
      at = at.saturating_add(1);
      self.types.tick();
      if !self.charge(1) {
        return Err(Stop::Steps);
      }
      if self.stands_for(written, interface.ty)?.is_some()
        && let Some(FlatPlace::Member(place)) = self.types.flat_place(flat, interface.ty)
      {
        found = self.choices.also(found, place);
      }
    }
    let stand = match found {
      Fitting::None => Stand::Nowhere,
      Fitting::One(first) => match self.choices.tied_at(first) {
        Some(place) => match self.types.flat_members(flat).get(place as usize) {
          Some(&FlatMember { way, .. }) => Stand::At(StandAt {
            way: Way {
              implements: Some(written),
              ..self.way_to(way)
            },
            member: written,
          }),
          None => Stand::Nowhere,
        },
        None => Stand::Nowhere,
      },
      Fitting::More { first, .. } => Stand::Tie(first),
    };
    self.choices.stands.insert((union, written), stand);
    Ok(stand)
  }

  /// Where `member`, one of a union or a union among them, stands: at the end of its own way.
  fn stands_as(&self, member: FlatMember) -> Stand {
    let FlatMember { ty: member, way } = member;
    Stand::At(StandAt {
      way: self.way_to(way),
      member,
    })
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

  /// Whether `ty` is a closed union type.
  pub(super) fn is_union(&self, ty: TyId) -> bool {
    self.builder.ty_closed(ty)
      && matches!(
        self.builder.ty_shape(ty),
        Some(Shape::Named(def)) if self.builder.def_kind(def) == Some(DefKind::Union)
      )
  }

  /// What the closed type `ty` takes when it is a named one, in a tree that leans on types'
  /// defaults when `leans`.
  pub(super) fn named_base(&mut self, ty: TyId, leans: bool) -> Result<Option<Base>, Stop> {
    match self.builder.ty_shape(ty) {
      Some(Shape::Named(def)) => self.base(def, ty, leans),
      _ => Ok(None),
    }
  }

  /// Why the node of `at` may not stand where it does, when what it is given for forbids `null`
  /// and it reads as one.
  fn forbidden(&mut self, at: At) -> Result<Option<Why>, Stop> {
    let given = match at.forbid {
      Forbid::Nothing => return Ok(None),
      Forbid::NonNull => return Ok(self.reads_as_null(at)?.then_some(Why::Null)),
      Forbid::Field(given) => given,
    };
    let GivenField {
      def,
      field,
      non_null,
      alone,
    } = given;
    if !given.asks() || !self.reads_as_null(at)? {
      return Ok(None);
    }
    // A field with a default is not required, whatever its type.
    if non_null && !self.raw.defaults.contains_key(&field) {
      return Ok(Some(Why::Required(RequiredField { def, field })));
    }
    Ok(alone.then_some(Why::OneOfNull(def)))
  }

  /// Whether the node of `at` reads as `null`: the literal, in a block or not, or a path to a
  /// constant whose value is `null`, but for one refused for sharing its name with a value of the
  /// enum expected.
  pub(super) fn reads_as_null(&mut self, at: At) -> Result<bool, Stop> {
    Ok(match self.kind(at.node) {
      RawKind::Null => true,
      RawKind::Path(_) => self
        .names_for_null(at)?
        .is_some_and(|constant: DefId| self.constant_is_null(constant)),
      _ => false,
    })
  }

  /// The constant whose value [`reads_as_null`](Self::reads_as_null) reads for the node of `at`:
  /// the node is a path; its type is closed, or there is none; the name is found, and is not
  /// ambiguous; and it does not collide with a value of the enum expected.
  fn names_for_null(&mut self, at: At) -> Result<Option<DefId>, Stop> {
    let RawKind::Path(row) = self.kind(at.node) else {
      return Ok(None);
    };
    if at.ty.is_some_and(|ty: TyId| !self.builder.ty_closed(ty)) {
      return Ok(None);
    }
    let Some(tree) = self.raw_tree(at.read) else {
      return Ok(None);
    };
    let ConstantLookup::Found(constant) = self.lookup_constant(row, tree) else {
      return Ok(None);
    };
    if let Some(ty) = at.ty
      && self.collision(row, ty, constant)?.is_some()
    {
      return Ok(None);
    }
    Ok(Some(constant))
  }

  /// The constant [`classify`](Self::classify) asks whether it is `null` for the node of `at`: the
  /// one [`reads_as_null`](Self::reads_as_null) reads, when the node stands for a field that is
  /// non-null or alone, or under a type written with `!`, which is when
  /// [`forbidden`](Self::forbidden) asks. Its value must be known first.
  pub(super) fn asked_for_null(&mut self, at: At) -> Result<Option<DefId>, Stop> {
    match at.forbid {
      Forbid::Field(field) if field.asks() => self.names_for_null(at),
      Forbid::NonNull => self.names_for_null(at),
      Forbid::Field(_) | Forbid::Nothing => Ok(None),
    }
  }

  /// What `kind`, of a tree that leans on types' defaults when `leans`, is made against `ty`, no
  /// union, told by the three and, for a type that names type parameters, by the walk's definition:
  /// no literal is read. When `opens`, such a type is read by its shape, as any other is.
  fn class_of(
    &mut self,
    kind: RawKind,
    ty: Option<TyId>,
    leans: bool,
    opens: bool,
  ) -> Result<Class, Stop> {
    // Asked before the type, so that no type that keeps a literal as written keeps the text of a
    // value lowering refused whole. A refused node nested in a list a custom scalar keeps whole is
    // never asked about: the list's text is kept with it, a suffixed integer of an unavailable
    // width among it. One nested in a list a `bytes` value reads is met by that reading, unasked,
    // and `reported_by_lowering` keeps its refusal silent.
    if matches!(kind, RawKind::Refused) {
      return Ok(Class::Refused);
    }
    let Some(ty) = ty else {
      return Ok(Class::NoValue);
    };
    if !opens && !self.builder.ty_closed(ty) {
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
      return Ok(if never {
        Class::NotNull
      } else {
        Class::NoValue
      });
    }
    let class = match self.builder.ty_shape(ty) {
      Some(Shape::Named(def)) => match (self.base(def, ty, leans)?, kind) {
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
        (None, _) => return Ok(Class::NoValue),
      },
      Some(Shape::List(element)) => match kind {
        RawKind::List => Class::List(element),
        _ => Class::Lone(element),
      },
      Some(Shape::Param(_) | Shape::Unresolved) | None => return Ok(Class::NoValue),
    };
    if matches!(kind, RawKind::Null) {
      return Ok(if self.builder.ty_non_null(ty) {
        Class::NotNull
      } else {
        Class::Null
      });
    }
    Ok(class)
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
      Some(Shape::Named(def)) if matches!(self.plain_base(def, ty, false), Some(Base::Kept))
    )
  }

  /// Whether `ty` is a closed type whose innermost non-list type can take a value, in a tree that
  /// leans on types' defaults when `leans`.
  pub(super) fn takes_value(&mut self, ty: Option<TyId>, leans: bool) -> Result<bool, Stop> {
    let Some(ty) = ty else {
      return Ok(false);
    };
    if !self.builder.ty_closed(ty) {
      return Ok(false);
    }
    let under = self.under_lists(ty);
    Ok(self.named_base(under, leans)?.is_some())
  }

  /// `ty`, its lists taken off.
  pub(super) fn under_lists(&self, ty: TyId) -> TyId {
    let mut ty = ty;
    // An element is interned before its list, so the walk goes down and ends.
    while let Some(Shape::List(element)) = self.builder.ty_shape(ty)
      && element < ty
    {
      ty = element;
    }
    ty
  }

  /// The value of the enum `ty` expects, or of the first enum among the members of the union it
  /// does, its lists taken off, that shares its name with `constant`, as the path at `row` names it: its last segment, whatever root and segments stand
  /// before it, since a constant used against an enum may share its name with none of the enum's
  /// values. A name `use … as` gives is the one written, and so the one compared.
  fn collision(&mut self, row: u32, ty: TyId, constant: DefId) -> Result<Option<Collision>, Stop> {
    let Some(&(name, _)) = self
      .raw
      .paths
      .get(row as usize)
      .and_then(|path: &RawPath| self.raw.path_segments(*path).last())
    else {
      return Ok(None);
    };
    let inner = self.under_lists(ty);
    let Some(Shape::Named(def)) = self.builder.ty_shape(inner) else {
      return Ok(None);
    };
    let found = match self.builder.def_kind(def) {
      Some(DefKind::Enum) => self
        .members
        .get(&(def, name))
        .map(|&member: &MemberId| (def, member)),
      Some(DefKind::Union) if self.builder.ty_closed(inner) => self.enum_in(inner, name)?,
      _ => None,
    };
    Ok(found.map(|(of, member): (DefId, MemberId)| Collision {
      constant,
      of,
      member,
    }))
  }
}

#[cfg(test)]
mod tests;
