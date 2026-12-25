//! Another crate has value types with a trait of its own, and one generic adapter to this one. It
//! needs nothing special.

use smear_resolver::{
  Answers, Failure, Input, Kind, Lent, Local, Output, Resolver, Shared, Type, Utf8Bytes, Value,
  Written, object, read,
};

/// What the other crate has: a value that writes itself into a sink, and is read from text.
mod other {
  pub trait Sink {
    fn number(&mut self, number: i64);
    fn text(&mut self, text: &str);
  }

  pub trait Stored: Sized + 'static {
    const NAME: &'static str;
    fn write(&self, sink: &mut impl Sink);
    fn parse(text: &str) -> Option<Self>;
  }

  #[derive(Clone, Copy, Debug, PartialEq)]
  pub struct Day(pub u16);

  impl Stored for Day {
    const NAME: &'static str = "Day";
    fn write(&self, sink: &mut impl Sink) {
      sink.text(&format!("day {}", self.0));
    }
    fn parse(text: &str) -> Option<Self> {
      text.strip_prefix("day ")?.parse().ok().map(Self)
    }
  }

  #[derive(Clone, Copy, Debug, PartialEq)]
  pub struct Weight(pub i64);

  impl Stored for Weight {
    const NAME: &'static str = "Weight";
    fn write(&self, sink: &mut impl Sink) {
      sink.number(self.0);
    }
    fn parse(text: &str) -> Option<Self> {
      text.parse().ok().map(Self)
    }
  }
}

use other::{Day, Sink, Stored, Weight};

/// The adapter.
#[derive(Clone, Debug, PartialEq)]
struct As<T>(T);

struct Into<K: Kind>(Value<K>);

impl<K: Kind> Sink for Into<K> {
  fn number(&mut self, number: i64) {
    self.0 = Value::Int(number);
  }

  fn text(&mut self, text: &str) {
    self.0 = Value::Text(Utf8Bytes::copy_from_str(text));
  }
}

impl<T: Stored> As<T> {
  fn value<K: Kind>(&self) -> Value<K> {
    let mut sink = Into(Value::Null);
    self.0.write(&mut sink);
    sink.0
  }
}

impl<T: Stored, K: Kind> Output<K> for As<T> {
  fn describe() -> Type {
    Type::Named(T::NAME)
  }

  fn view(part: Lent<'_, Self, K>) -> Value<K> {
    part.get().value()
  }

  fn into_value(self) -> Value<K> {
    self.value()
  }
}

impl<T: Stored, K: Kind> Input<K> for As<T> {
  fn describe() -> Type {
    Type::Named(T::NAME)
  }

  fn read(written: &Written<K>) -> Result<Self, Failure> {
    let read = match written {
      Written::Text(text) => T::parse(text),
      _ => None,
    };
    read.map(Self).ok_or_else(|| written.mismatch(T::NAME))
  }
}

struct Parcel {
  sent: Day,
  weight: Option<Weight>,
  days: Vec<Day>,
}

struct Shop;

impl Resolver for Shop {
  type Context = ();
  type Error = Failure;
}

fn table<K>() -> Answers<Shop, K>
where
  K: Kind + smear_resolver::Holds<Parcel> + smear_resolver::Holds<Vec<As<Day>>>,
{
  [object(
    "Parcel",
    [
      ("sent", read(|parcel: &Parcel| As(parcel.sent))),
      ("weight", read(|parcel: &Parcel| parcel.weight.map(As))),
      (
        "days",
        read(|parcel: &Parcel| parcel.days.iter().map(|&day| As(day)).collect::<Vec<_>>()),
      ),
    ],
  )]
  .into_iter()
  .collect()
}

fn printed<K: Kind>(value: impl Output<K>) -> String {
  format!("{:?}", value.into_value())
}

#[test]
fn one_adapter_answers_and_reads_every_type_of_the_other_crate() {
  assert_eq!(
    format!("{:?}", table::<Shared>()),
    r#"[Parcel(["sent", "weight", "days"])]"#
  );
  assert_eq!(
    format!("{:?}", table::<Local>()),
    r#"[Parcel(["sent", "weight", "days"])]"#
  );
  assert_eq!(printed::<Shared>(As(Day(3))), r#"Text("day 3")"#);
  assert_eq!(
    printed::<Local>(vec![Some(As(Weight(5))), None]),
    "List([Int(5), Null])"
  );
  let written = Written::<Local>::Text("day 4".into());
  assert_eq!(
    <Option<As<Day>> as Input<Local>>::read(&written).unwrap(),
    Some(As(Day(4)))
  );
  let failure = <As<Weight> as Input<Shared>>::read(&Written::Text("heavy".into())).unwrap_err();
  assert_eq!(failure.message(), "expected Weight, found a String");
}
