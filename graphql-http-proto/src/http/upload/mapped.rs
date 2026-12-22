//! A form's variables, with an upload in the place of each `null` that its `map` names.

#[cfg(all(test, feature = "std"))]
use core::cell::Cell;
use core::{cmp::Ordering, iter::once, ops::Range};
use std::vec::Vec;

use graphql_proto::{
  coerce::{Input, InputKind},
  json::{Elements, Members, Value},
};

/// What every path begins with.
const ROOT: &str = "variables.";

/// The mapped paths of one request, resolved against its variables: for each container on a path,
/// which of its children are mapped, by position and in document order.
///
/// It holds places and numbers alone, so it is dropped in one step however long a path was.
#[derive(Debug)]
pub(crate) struct Mapped {
  /// The children of each container, as a range of `children`. The variables themselves are the
  /// first.
  containers: Vec<Range<usize>>,
  children: Vec<Child>,
  /// How many members and elements the walk stepped over.
  #[cfg(all(test, feature = "std"))]
  stepped: usize,
  /// How many octets of the paths it looked at, each as often as it did.
  #[cfg(all(test, feature = "std"))]
  looked_at: usize,
}

/// A child of a container that a path goes through.
#[derive(Clone, Copy, Debug)]
struct Child {
  /// Its place in the container.
  position: usize,
  leads: Leads,
}

#[derive(Clone, Copy, Debug)]
enum Leads {
  /// It is a `null` that stands for the upload with this number.
  Upload(u32),
  /// It is a container with mapped children of its own, at this index of `containers`.
  Inside(usize),
}

/// One path behind [`ROOT`], and its number.
struct Path<'p> {
  rest: &'p str,
  opaque: u32,
  /// What of it names a child of the container that it was taken into last.
  segment: &'p str,
  #[cfg(all(test, feature = "std"))]
  looked_at: Cell<usize>,
}

impl<'p> Path<'p> {
  const fn new(rest: &'p str, opaque: u32) -> Self {
    Self {
      rest,
      opaque,
      segment: "",
      #[cfg(all(test, feature = "std"))]
      looked_at: Cell::new(0),
    }
  }

  /// Takes it into a container whose children are named by the segments at `offset`.
  ///
  /// The end of a segment is looked for here and nowhere else. One request can bring a segment as
  /// long as `map` and an object of a hundred thousand members, each of which is compared with it.
  fn go_to(&mut self, offset: usize) {
    let rest = self.rest.get(offset..).unwrap_or_default();
    self.segment = rest.split_once('.').map_or(rest, |(segment, _)| segment);
    #[cfg(all(test, feature = "std"))]
    self.look_at(self.segment.len());
  }

  /// How its segment stands to `name`. That reads no more of it than `name` is long.
  fn compare(&self, name: &str) -> Ordering {
    #[cfg(all(test, feature = "std"))]
    self.look_at(self.segment.len().min(name.len()));
    self.segment.cmp(name)
  }

  #[cfg(all(test, feature = "std"))]
  fn look_at(&self, octets: usize) {
    self.looked_at.set(self.looked_at.get() + octets);
  }
}

/// One container that is still to be walked.
struct Frame<'v> {
  value: Value<'v>,
  /// The sorted paths that go into it. They are one another's equals up to `offset`.
  paths: Range<usize>,
  /// Where the segments begin that name its children.
  offset: usize,
  /// Its index in `containers`.
  container: usize,
}

/// The walk of the variables, which places each path.
struct Walk<'p, 'v> {
  paths: Vec<Path<'p>>,
  placed: usize,
  waiting: Vec<Frame<'v>>,
  mapped: Mapped,
}

impl<'v> Walk<'_, 'v> {
  fn stepped(&mut self) {
    #[cfg(all(test, feature = "std"))]
    {
      self.mapped.stepped += 1;
    }
  }

  /// The paths of `frame`.
  fn paths_of(&self, frame: &Frame<'v>) -> &[Path<'_>] {
    self.paths.get(frame.paths.clone()).unwrap_or_default()
  }

  /// The paths of `frame` that go on to the member `name`.
  fn towards(&self, frame: &Frame<'v>, name: &str) -> Range<usize> {
    let paths = self.paths_of(frame);
    let before = paths.partition_point(|path| path.compare(name).is_lt());
    let behind = paths.partition_point(|path| path.compare(name).is_le());
    let start = frame.paths.start;
    start.saturating_add(before)..start.saturating_add(behind)
  }

  /// Walks one container whole, so that its mapped children stand together. `None` when a path
  /// leads nowhere.
  fn enter(&mut self, frame: Frame<'v>) -> Option<()> {
    for path in self.paths.get_mut(frame.paths.clone()).unwrap_or_default() {
      path.go_to(frame.offset);
    }
    let first = self.mapped.children.len();
    match &frame.value {
      Value::Object(members) => {
        for (position, (name, value)) in members.clone().enumerate() {
          self.stepped();
          let found = self.towards(&frame, name);
          if !found.is_empty() {
            self.place(position, value, found, frame.offset)?;
          }
        }
      }
      Value::Array(elements) => {
        let mut wanted = self.indices(&frame)?.into_iter().peekable();
        for (position, value) in elements.clone().enumerate() {
          self.stepped();
          if let Some((_, found)) = wanted.next_if(|(index, _)| *index == position) {
            self.place(position, value, found, frame.offset)?;
          }
        }
      }
      // A path goes on below a value that has no children.
      Value::Null | Value::Bool(_) | Value::Number(_) | Value::String(_) => return None,
    }
    let children = first..self.mapped.children.len();
    *self.mapped.containers.get_mut(frame.container)? = children;
    Some(())
  }

  /// The elements that the paths of `frame` go on to, by index. They are sorted as text there, and
  /// an array is walked by number.
  fn indices(&self, frame: &Frame<'v>) -> Option<Vec<(usize, Range<usize>)>> {
    let paths = self.paths_of(frame);
    let mut indices = Vec::new();
    let mut from = 0_usize;
    while let Some(path) = paths.get(from) {
      let segment = path.segment;
      let rest = paths.get(from..).unwrap_or_default();
      let alike = rest.partition_point(|path| path.compare(segment).is_eq());
      let start = frame.paths.start.saturating_add(from);
      indices.push((index_of(segment)?, start..start.saturating_add(alike)));
      from = from.saturating_add(alike);
    }
    indices.sort_unstable_by_key(|(index, _)| *index);
    Some(indices)
  }

  /// Places the paths `found`, whose segment at `offset` names the child `value` at `position`.
  fn place(
    &mut self,
    position: usize,
    value: Value<'v>,
    found: Range<usize>,
    offset: usize,
  ) -> Option<()> {
    // The shortest of them stands first, so if one ends here, it is this one.
    let path = self.paths.get(found.start)?;
    let end = offset.saturating_add(path.segment.len());
    let leads = if end == path.rest.len() {
      if found.len() != 1 || !matches!(value, Value::Null) {
        return None;
      }
      self.placed = self.placed.saturating_add(1);
      Leads::Upload(path.opaque)
    } else {
      let container = self.mapped.containers.len();
      self.mapped.containers.push(0..0);
      self.waiting.push(Frame {
        value,
        paths: found,
        offset: end.saturating_add(1),
        container,
      });
      Leads::Inside(container)
    };
    self.mapped.children.push(Child { position, leads });
    Some(())
  }
}

/// The index that `segment` spells, in the one way an index is spelled.
fn index_of(segment: &str) -> Option<usize> {
  let plain = segment == "0" || !segment.starts_with('0');
  let digits = segment.bytes().all(|octet| octet.is_ascii_digit());
  // An empty one is no number.
  (plain && digits).then(|| segment.parse().ok())?
}

impl Mapped {
  /// Resolves `paths` against `variables`. The number of a path's upload is its place in `paths`,
  /// which are not empty.
  ///
  /// `None` when a path does not begin with `variables.`, leads nowhere, leads to something other
  /// than `null`, or names a place that another has named.
  ///
  /// Each member and element is stepped over at most once, whatever the paths are. A walk for each
  /// path would let one request ask for as many steps as its paths times its members. A step
  /// compares the member's name with a few of the paths, and costs that name there, however long
  /// they are.
  pub(crate) fn resolve(variables: Value<'_>, paths: &[&str]) -> Option<Self> {
    let mut sorted = Vec::with_capacity(paths.len());
    for (opaque, path) in paths.iter().enumerate() {
      let rest = path.strip_prefix(ROOT)?;
      sorted.push(Path::new(rest, u32::try_from(opaque).ok()?));
    }
    // By segment, and not as plain text: a `-` sorts in front of a `.`.
    sorted.sort_unstable_by(|a, b| a.rest.split('.').cmp(b.rest.split('.')));
    let all = sorted.len();
    let mut walk = Walk {
      paths: sorted,
      placed: 0,
      waiting: Vec::new(),
      mapped: Self {
        containers: once(0..0).collect(),
        children: Vec::new(),
        #[cfg(all(test, feature = "std"))]
        stepped: 0,
        #[cfg(all(test, feature = "std"))]
        looked_at: 0,
      },
    };
    walk.waiting.push(Frame {
      value: variables,
      paths: 0..all,
      offset: 0,
      container: 0,
    });
    while let Some(frame) = walk.waiting.pop() {
      walk.enter(frame)?;
    }
    #[cfg(all(test, feature = "std"))]
    {
      walk.mapped.looked_at = walk.paths.iter().map(|path| path.looked_at.get()).sum();
    }
    (walk.placed == all).then_some(walk.mapped)
  }

  /// The `variables` it was resolved against, with the uploads in their places.
  pub(crate) fn view<'t>(&'t self, variables: Value<'t>) -> MappedInput<'t> {
    self.container(0, variables)
  }

  /// The view of the container `value`, whose index in `containers` is `index`.
  fn container<'t>(&'t self, index: usize, value: Value<'t>) -> MappedInput<'t> {
    let children = self
      .containers
      .get(index)
      .and_then(|range| self.children.get(range.clone()));
    MappedInput {
      mapped: self,
      view: View::Json {
        value,
        children: children.unwrap_or_default(),
      },
    }
  }
}

/// The variables with each mapped `null` read as [`InputKind::Opaque`].
#[derive(Debug, Clone)]
pub(crate) struct MappedInput<'t> {
  mapped: &'t Mapped,
  view: View<'t>,
}

#[derive(Debug, Clone)]
enum View<'t> {
  /// The upload with this number.
  Upload(u32),
  Json {
    value: Value<'t>,
    /// Those of its children that are mapped, or lead to one that is.
    children: &'t [Child],
  },
}

impl<'t> MappedInput<'t> {
  const fn json(&self) -> Option<&Value<'t>> {
    match &self.view {
      View::Json { value, .. } => Some(value),
      View::Upload(_) => None,
    }
  }
}

/// The children of a container, each with what is mapped in it.
///
/// They come in document order and so do the mapped ones, so the two are merged by position.
struct Children<'t, I> {
  values: I,
  position: usize,
  mapped: &'t Mapped,
  children: &'t [Child],
}

impl<'t, I> Children<'t, I> {
  fn new(values: I, mapped: &'t Mapped, children: &'t [Child]) -> Self {
    Self {
      values,
      position: 0,
      mapped,
      children,
    }
  }

  /// The view of `value`, the child at the position that comes next.
  fn view(&mut self, value: Value<'t>) -> MappedInput<'t> {
    let position = self.position;
    self.position = position.saturating_add(1);
    let mapped = self.mapped;
    match self.children.split_first() {
      Some((child, rest)) if child.position == position => {
        self.children = rest;
        match child.leads {
          Leads::Upload(opaque) => MappedInput {
            mapped,
            view: View::Upload(opaque),
          },
          Leads::Inside(index) => mapped.container(index, value),
        }
      }
      _ => MappedInput {
        mapped,
        view: View::Json {
          value,
          children: &[],
        },
      },
    }
  }
}

impl<'t> Iterator for Children<'t, Elements<'t>> {
  type Item = MappedInput<'t>;

  fn next(&mut self) -> Option<Self::Item> {
    let value = self.values.next()?;
    Some(self.view(value))
  }
}

impl<'t> Iterator for Children<'t, Members<'t>> {
  type Item = (&'t str, MappedInput<'t>);

  fn next(&mut self) -> Option<Self::Item> {
    let (name, value) = self.values.next()?;
    Some((name, self.view(value)))
  }
}

impl Input for MappedInput<'_> {
  fn kind(&self) -> InputKind {
    match &self.view {
      View::Upload(opaque) => InputKind::Opaque(*opaque),
      View::Json { value, .. } => value.kind(),
    }
  }

  fn as_bool(&self) -> Option<bool> {
    self.json()?.as_bool()
  }

  fn as_number(&self) -> Option<&str> {
    self.json()?.as_number()
  }

  fn as_str(&self) -> Option<&str> {
    self.json()?.as_str()
  }

  fn elements(&self) -> Option<impl Iterator<Item = Self> + '_> {
    match &self.view {
      View::Json {
        value: Value::Array(elements),
        children,
      } => Some(Children::new(elements.clone(), self.mapped, *children)),
      _ => None,
    }
  }

  fn members(&self) -> Option<impl Iterator<Item = (&str, Self)> + '_> {
    fn reborrow<'a, 't: 'a>(
      (name, value): (&'t str, MappedInput<'t>),
    ) -> (&'a str, MappedInput<'t>) {
      (name, value)
    }
    match &self.view {
      View::Json {
        value: Value::Object(members),
        children,
      } => Some(Children::new(members.clone(), self.mapped, *children).map(reborrow)),
      _ => None,
    }
  }
}

#[cfg(all(test, feature = "std"))]
mod tests;
