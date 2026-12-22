//! What a request accepts as its answer: a JSON media type, by the rules of graphql-http 1.23.3
//! (`src/handler.ts`), or an event stream.

use ::fulmar::proto::http_semantics::{
  grammar::{list_elements, trim_ows},
  media::{self, MediaRange, Weight},
};

use crate::{RequestHead, ResponseMedia};

/// What a request is answered in.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum Media {
  /// One result, as this JSON media type.
  Json(ResponseMedia),
  /// Server-sent events, one for each result.
  EventStream {
    /// `Accept` is `text/event-stream` and nothing else. Such a client reads errors from the stream
    /// too, where the answer to any other can still be JSON.
    exact: bool,
  },
}

/// The media ranges of `Accept` that can pick an answer.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Named {
  GraphqlResponseJson,
  Json,
  AnyApplication,
  Any,
  EventStream,
}

impl Named {
  fn of(range: &MediaRange<'_>) -> Option<Self> {
    let Some(ty) = range.ty() else {
      return Some(Self::Any);
    };
    if !ty.eq_ignore_ascii_case("application") {
      let is_stream = ty.eq_ignore_ascii_case("text")
        && range
          .subtype()
          .is_some_and(|subtype| subtype.eq_ignore_ascii_case("event-stream"));
      return is_stream.then_some(Self::EventStream);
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
    let picks_json = matches!(self, Self::Json | Self::AnyApplication | Self::Any);
    range.params().all(|param| {
      param.is_ok_and(|(name, value)| {
        !name.eq_ignore_ascii_case(b"charset")
          || value.eq_unescaped_ignore_ascii_case("utf-8")
          || (picks_json && value.eq_unescaped_ignore_ascii_case("utf8"))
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
  event_stream: Option<Preference>,
}

/// The JSON media type that is preferred, and how much it is.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
struct Picked {
  media: ResponseMedia,
  weight: Weight,
}

impl Preferences {
  fn note(&mut self, named: Named, preference: Preference) {
    let kept = match named {
      Named::GraphqlResponseJson => &mut self.graphql_response_json,
      Named::Json => &mut self.json,
      Named::AnyApplication => &mut self.any_application,
      Named::Any => &mut self.any,
      Named::EventStream => &mut self.event_stream,
    };
    if kept.is_none_or(|kept| preference.weight > kept.weight) {
      *kept = Some(preference);
    }
  }

  fn pick(&self, exact: bool) -> Option<Media> {
    let json = self.pick_json();
    // Only its own name picks the stream: a client that takes anything reads one result, and may
    // know nothing of events.
    if let Some(stream) = self.event_stream
      && stream.weight > Weight::ZERO
      && json.is_none_or(|json| stream.weight >= json.weight)
    {
      return Some(Media::EventStream { exact });
    }
    json.map(|json| Media::Json(json.media))
  }

  fn pick_json(&self) -> Option<Picked> {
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
      return Some(Picked {
        media: ResponseMedia::GraphqlResponseJson,
        weight: graphql.weight,
      });
    }
    json
      .filter(|json| json.weight > Weight::ZERO)
      .map(|json| Picked {
        media: ResponseMedia::Json,
        weight: json.weight,
      })
  }
}

/// Whether the whole `Accept` field is `text/event-stream`, without a parameter.
fn is_exactly_a_stream(head: &RequestHead) -> bool {
  let mut lines = head.headers("Accept");
  let (Some(line), None) = (lines.next(), lines.next()) else {
    return false;
  };
  trim_ows(line).eq_ignore_ascii_case(b"text/event-stream")
}

/// What to answer the request of `head` in, or `None` when it accepts nothing this server writes. A
/// request that names no media type at all gets `absent`.
pub(crate) fn negotiate(head: &RequestHead, absent: ResponseMedia) -> Option<Media> {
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
    preferences.pick(is_exactly_a_stream(head))
  } else {
    Some(Media::Json(absent))
  }
}

#[cfg(all(test, feature = "std"))]
mod tests;
