//! Which JSON media type a request accepts, by the rules of graphql-http 1.23.3
//! (`src/handler.ts`).

use ::fulmar::proto::http_semantics::{
  grammar::list_elements,
  media::{self, MediaRange, Weight},
};

use crate::{RequestHead, ResponseMedia};

/// The media ranges of `Accept` that can pick a JSON media type.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Named {
  GraphqlResponseJson,
  Json,
  AnyApplication,
  Any,
}

impl Named {
  fn of(range: &MediaRange<'_>) -> Option<Self> {
    let Some(ty) = range.ty() else {
      return Some(Self::Any);
    };
    if !ty.eq_ignore_ascii_case("application") {
      return None;
    }
    match range.subtype() {
      None => Some(Self::AnyApplication),
      Some(subtype) if subtype.eq_ignore_ascii_case("json") => Some(Self::Json),
      Some(subtype) if subtype.eq_ignore_ascii_case("graphql-response+json") => {
        Some(Self::GraphqlResponseJson)
      }
      Some(_) => None,
    }
  }

  /// Whether every parameter of `range` can be met. Only `charset` is looked at, and this server
  /// writes UTF-8. The reference also reads `utf8` where `application/json` can be picked.
  fn is_met(self, range: &MediaRange<'_>) -> bool {
    range.params().all(|param| {
      param.is_ok_and(|(name, value)| {
        !name.eq_ignore_ascii_case(b"charset")
          || value.eq_unescaped_ignore_ascii_case("utf-8")
          || (self != Self::GraphqlResponseJson && value.eq_unescaped_ignore_ascii_case("utf8"))
      })
    })
  }
}

/// One element of `Accept`.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
struct Preference {
  weight: Weight,
  /// Its place among all the elements, over all the field's lines.
  position: usize,
}

/// The heaviest element of each range, and the first of equals.
#[derive(Clone, Copy, PartialEq, Eq, Debug, Default)]
struct Preferences {
  graphql_response_json: Option<Preference>,
  json: Option<Preference>,
  any_application: Option<Preference>,
  any: Option<Preference>,
}

impl Preferences {
  fn note(&mut self, named: Named, preference: Preference) {
    let kept = match named {
      Named::GraphqlResponseJson => &mut self.graphql_response_json,
      Named::Json => &mut self.json,
      Named::AnyApplication => &mut self.any_application,
      Named::Any => &mut self.any,
    };
    if kept.is_none_or(|kept| preference.weight > kept.weight) {
      *kept = Some(preference);
    }
  }

  fn pick(&self) -> Option<ResponseMedia> {
    let wildcard = self.any_application.or(self.any);
    let json = self.json.or(wildcard);
    let graphql = self.graphql_response_json.or(wildcard);
    if let Some(graphql) = graphql
      && graphql.weight > Weight::ZERO
      && json.is_none_or(|json| {
        graphql.weight > json.weight
          || (graphql.weight == json.weight
            && self.graphql_response_json.is_some()
            && graphql.position < json.position)
      })
    {
      return Some(ResponseMedia::GraphqlResponseJson);
    }
    json
      .is_some_and(|json| json.weight > Weight::ZERO)
      .then_some(ResponseMedia::Json)
  }
}

/// The media type to answer the request of `head` in, or `None` when it accepts neither. A request
/// that names no media type at all gets `absent`.
pub(crate) fn negotiate(head: &RequestHead, absent: ResponseMedia) -> Option<ResponseMedia> {
  let mut preferences = Preferences::default();
  let mut names_any = false;
  // Each element is read on its own, since a list is given up at the first element that cannot be
  // read and the reference reads past it. Like the reference, this splits at every comma, one
  // inside a quoted string included.
  for (position, element) in head.headers("Accept").flat_map(list_elements).enumerate() {
    names_any = true;
    let Some(Ok(range)) = media::accept([element]).next() else {
      continue;
    };
    let Some(named) = Named::of(&range) else {
      continue;
    };
    if named.is_met(&range) {
      let weight = range.weight();
      preferences.note(named, Preference { weight, position });
    }
  }
  if names_any {
    preferences.pick()
  } else {
    Some(absent)
  }
}

#[cfg(all(test, feature = "std"))]
mod tests;
