//! What every resolver of a program shares, and what each call lends it.

use core::{
  any::Any,
  error::Error,
  fmt::{self, Write as _},
  iter,
};
use std::{
  io::{self, Write as _},
  string::String,
};

use crate::Failure;

#[cfg(test)]
mod tests;

/// The one who answers the fields of a schema: a shop with its database.
///
/// A build writes a trait for each type of the schema, `ProductResolver` for `Product`, whose
/// methods are its fields, and whose supertrait this is.
///
/// ```
/// use smear_resolver::{Cx, Failure, Resolver};
///
/// struct Visitor {
///   name: String,
/// }
///
/// struct Shop;
///
/// impl Resolver for Shop {
///   type Context = std::sync::Arc<Visitor>;
///   type Error = Failure;
/// }
///
/// impl Shop {
///   fn greeting(&self, cx: Cx<'_, Self>) -> Result<String, Failure> {
///     Ok(format!("hello {}", cx.context().name))
///   }
/// }
///
/// // A resolver is a method, so a test calls it.
/// let visitor = std::sync::Arc::new(Visitor { name: "Ada".into() });
/// assert_eq!(Shop.greeting(Cx::of(&visitor)).unwrap(), "hello Ada");
/// ```
pub trait Resolver: 'static {
  /// Who asks, and whatever else the resolvers of one view of the data share, as a snapshot of the
  /// database is.
  type Context: Clone + 'static;

  /// What goes wrong here, or [`Infallible`](core::convert::Infallible) where nothing does. Its `From`
  /// for [`Failure`] says what a client reads of it.
  type Error: Into<Failure>;

  /// The context of a new view of the data, from the one that was authenticated.
  ///
  /// It is called once for a query, and once for each event of a subscription. For a mutation it is
  /// called twice for each root field: for its resolver, and again for all that is selected below
  /// it, which so sees what the resolver has written.
  fn begin(&self, context: &Self::Context) -> Self::Context {
    context.clone()
  }

  /// Is told what a client reads as "internal error": the field, as `Product.reviews`, and what was
  /// given to [`Failure::internal`]. Of one call it is told the first of these, however many of its
  /// parents failed.
  ///
  /// This body writes a line to standard error, until the application has a better place for it.
  fn report(&self, _context: &Self::Context, field: &str, error: &(dyn Error + 'static)) {
    // Where standard error is closed nobody reads it, and that is no reason to panic.
    let _ = writeln!(io::stderr(), "{}", line(field, error));
  }
}

/// `error` and its sources, in one line. It ends after thirty-two of them, since an error may be its
/// own source. A control character, which could end the line or steer a terminal, is a space.
fn line(field: &str, error: &(dyn Error + 'static)) -> String {
  let errors = iter::successors(Some(error), |&error| error.source()).take(32);
  let line = errors.fold(String::from(field), |mut line, error| {
    let _ = write!(line, ": {error}");
    line
  });
  line.replace(char::is_control, " ")
}

/// What a call lends its resolver, beside the parents and the arguments.
///
/// `W` puts names on what is [wanted](Self::want): a build writes `ProductCx<'_, Self>` for
/// `Cx<'_, Self, ProductWant<'_>>`. In an `async fn` the `'_` have to be written.
pub struct Cx<'c, R: Resolver + ?Sized, W = Want<'c>> {
  context: &'c R::Context,
  parts: &'c dyn Parts,
  want: W,
}

impl<'c, R: Resolver + ?Sized, W: Copy> Cx<'c, R, W> {
  /// Who asks, and what else the resolvers of this view of the data share.
  pub const fn context(&self) -> &'c R::Context {
    self.context
  }

  /// Which fields are selected below this one.
  pub const fn want(&self) -> W {
    self.want
  }

  /// What one transport has beside the call, as the headers of an HTTP response are. It is `None`
  /// over any other, so a resolver that asks for it says that it can do without.
  pub fn part<P: Any>(&self) -> Option<P> {
    let mut part = None;
    self.parts.part(&mut part);
    part
  }
}

impl<'c, R: Resolver + ?Sized> Cx<'c, R> {
  /// What a call lends.
  pub(crate) const fn new(context: &'c R::Context, parts: &'c dyn Parts, want: Want<'c>) -> Self {
    Self {
      context,
      parts,
      want,
    }
  }

  /// The same, with names on what is wanted.
  pub fn wanting<W: From<Want<'c>>>(self) -> Cx<'c, R, W> {
    Cx {
      context: self.context,
      parts: self.parts,
      want: self.want.into(),
    }
  }
}

impl<'c, R: Resolver + ?Sized, W: From<Want<'c>>> Cx<'c, R, W> {
  /// For a test of a resolver. It wants everything, and has no parts.
  pub fn of(context: &'c R::Context) -> Self {
    Self {
      context,
      parts: &Everything,
      want: Want(&Everything).into(),
    }
  }
}

impl<R: Resolver + ?Sized, W: Copy> Clone for Cx<'_, R, W> {
  fn clone(&self) -> Self {
    *self
  }
}

impl<R: Resolver + ?Sized, W: Copy> Copy for Cx<'_, R, W> {}

/// Prints nothing of who asks.
impl<R: Resolver + ?Sized, W> fmt::Debug for Cx<'_, R, W> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("Cx").finish_non_exhaustive()
  }
}

/// What a transport has beside its calls.
///
/// It is `Sync` in every kind of program. A [`Cx`] is one type for all of them, and in a shared one
/// it goes with a future from thread to thread.
pub(crate) trait Parts: Sync {
  /// Fills `part` if there is one. It is an `Option<P>`, for the type `P` that a resolver asks for.
  fn part(&self, part: &mut dyn Any);
}

/// Which fields of a type are wanted, each by its number in that type. A transport says so, out of a
/// document or of whatever else its clients select by. It is `Sync` for the reason that [`Parts`]
/// is.
///
/// For an interface or a union, the number is that of the object type among its members, and what
/// is below it is what is wanted of an object of that type.
pub(crate) trait Wanted: Sync {
  /// Whether the field is wanted.
  fn has(&self, field: u32) -> bool;

  /// What is wanted below the field. `None` where the field is not wanted, or has nothing below it.
  fn below(&self, field: u32) -> Option<&dyn Wanted>;
}

/// Which fields are wanted below a call. A build puts their names on it.
///
/// A field that is not wanted is not read, so a resolver may leave anything in its place.
#[derive(Clone, Copy)]
pub struct Want<'w>(&'w dyn Wanted);

impl<'w> Want<'w> {
  /// What `wanted` says.
  pub(crate) const fn new(wanted: &'w dyn Wanted) -> Self {
    Self(wanted)
  }
}

impl Want<'_> {
  /// Whether the field of this number is wanted.
  pub fn has(self, field: u32) -> bool {
    self.0.has(field)
  }

  /// What is wanted below the field of this number.
  pub fn below(self, field: u32) -> Option<Self> {
    self.0.below(field).map(Self)
  }
}

impl fmt::Debug for Want<'_> {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    f.debug_struct("Want").finish_non_exhaustive()
  }
}

/// Every field is wanted, and there are no parts.
pub(crate) struct Everything;

impl Wanted for Everything {
  fn has(&self, _: u32) -> bool {
    true
  }

  fn below(&self, _: u32) -> Option<&dyn Wanted> {
    Some(self)
  }
}

impl Parts for Everything {
  fn part(&self, _: &mut dyn Any) {}
}
