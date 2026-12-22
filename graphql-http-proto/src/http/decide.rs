//! What a request's head decides alone.

use ::fulmar::proto::http_semantics::{auth, grammar::list_elements, media::media_type};

use crate::{
  Event, LimitKind, Options, RequestHead,
  http::{
    exchange::{Content, expectations},
    negotiate::negotiate,
    origin::{Admission, Cors, admit},
    route::Route,
    status::{Field, Reply, Status, vary},
  },
};

/// What a head decides.
#[derive(Clone, PartialEq, Eq, Debug)]
pub(crate) struct Decision<'h> {
  pub(crate) reply: Reply<'h>,
  /// What to tell the driver beside the answer.
  pub(crate) event: Option<Event>,
}

/// The part of a decision that the request's route and origin do not add to.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
struct Verdict {
  status: Status,
  field: Option<Field>,
  close: bool,
  event: Option<Event>,
}

impl Verdict {
  const fn of(status: Status) -> Self {
    Self {
      status,
      field: None,
      close: false,
      event: None,
    }
  }

  const fn with_field(mut self, name: &'static str, value: &'static str) -> Self {
    self.field = Some(Field { name, value });
    self
  }
}

/// Decides the request of `head`, whose content is framed as `content`. The first step that answers
/// wins. A `refusing` connection serves nothing.
pub(crate) fn decide<'h>(
  head: &'h RequestHead,
  content: Content,
  options: &Options,
  refusing: bool,
) -> Decision<'h> {
  if refusing {
    return unrouted(Status::SERVICE_UNAVAILABLE, true);
  }
  let Some(route) = Route::of(head.path_and_query(), options) else {
    return unrouted(Status::NOT_FOUND, false);
  };
  let policy = options.cors();
  // A browser names its origin on every preflight, so one without is an `OPTIONS` like any other.
  let preflight = head.method() == "OPTIONS"
    && head.header("Origin").is_some()
    && head.header("Access-Control-Request-Method").is_some();
  let routed = |verdict: Verdict, cors: Option<Cors<'h>>| Decision {
    reply: Reply {
      status: verdict.status,
      field: verdict.field,
      vary: Some(vary(route, preflight)),
      cors,
      close: verdict.close,
    },
    event: verdict.event,
  };
  let allowed = match admit(head, policy) {
    Admission::Refused => return routed(Verdict::of(Status::FORBIDDEN), None),
    Admission::Allowed(allowed) => Some(allowed),
    Admission::Absent => None,
  };
  if preflight {
    let cors = allowed.and_then(|allowed| Cors::preflight(allowed, head, route, policy));
    let status = if cors.is_some() {
      Status::NO_CONTENT
    } else {
      Status::FORBIDDEN
    };
    return routed(Verdict::of(status), cors);
  }
  routed(
    judge(head, content, route, options),
    allowed.map(|allowed| Cors::response(allowed, route, policy)),
  )
}

/// An answer to a request that named no route, or was not asked for one.
fn unrouted(status: Status, close: bool) -> Decision<'static> {
  Decision {
    reply: Reply {
      status,
      field: None,
      vary: None,
      cors: None,
      close,
    },
    event: None,
  }
}

/// Decides a request to `route` that its origin may make.
fn judge(head: &RequestHead, content: Content, route: Route, options: &Options) -> Verdict {
  let method = head.method();
  if method == "OPTIONS" {
    return Verdict::of(Status::NO_CONTENT).with_field("Allow", route.allow_value());
  }
  if !route.methods().contains(&method) {
    return Verdict::of(Status::METHOD_NOT_ALLOWED).with_field("Allow", route.allow_value());
  }
  if expectations(head).has_other() {
    return Verdict::of(Status::EXPECTATION_FAILED);
  }
  if route == Route::Download {
    return Verdict::of(Status::NOT_FOUND);
  }
  let refused = if method == "POST" {
    refuse_content(head, content, options)
  } else {
    refuse_simple_get(head, options)
  };
  if let Some(verdict) = refused {
    return verdict;
  }
  if negotiate(head, options.absent_accept()).is_none() {
    return Verdict::of(Status::NOT_ACCEPTABLE).with_field(
      "Accept",
      "application/graphql-response+json; charset=utf-8, application/json; charset=utf-8",
    );
  }
  if !has_readable_credentials(head) {
    return Verdict::of(Status::BAD_REQUEST);
  }
  Verdict::of(Status::NOT_IMPLEMENTED)
}

/// Refuses a GET that any page could have a browser send, where the options ask for proof that a
/// script sent it. A script needs a preflight to send one of the fields that prove it.
fn refuse_simple_get(head: &RequestHead, options: &Options) -> Option<Verdict> {
  let proven = !options.csrf_on_get()
    || options
      .csrf_headers()
      .iter()
      .any(|name| head.header(name.as_str()).is_some());
  (!proven).then_some(Verdict::of(Status::BAD_REQUEST))
}

/// Refuses a POST whose content cannot be a JSON request within the limit.
fn refuse_content(head: &RequestHead, content: Content, options: &Options) -> Option<Verdict> {
  if !is_json(head) {
    return Some(Verdict::of(Status::UNSUPPORTED_MEDIA_TYPE));
  }
  let coded = head
    .headers("Content-Encoding")
    .flat_map(list_elements)
    .any(|coding| !coding.eq_ignore_ascii_case(b"identity"));
  if coded {
    return Some(
      Verdict::of(Status::UNSUPPORTED_MEDIA_TYPE).with_field("Accept-Encoding", "identity"),
    );
  }
  match content {
    Content::Counted(declared) if declared.get() > options.plain_body_max() => Some(Verdict {
      status: Status::CONTENT_TOO_LARGE,
      field: None,
      close: true,
      event: Some(Event::LimitHit {
        limit: LimitKind::RequestBody,
      }),
    }),
    Content::None | Content::Counted(_) | Content::Chunked => None,
  }
}

/// Whether the content is `application/json` in UTF-8, stated once.
fn is_json(head: &RequestHead) -> bool {
  let mut values = head.headers("Content-Type");
  let (Some(value), None) = (values.next(), values.next()) else {
    return false;
  };
  media_type(value).is_ok_and(|media| {
    media.ty().eq_ignore_ascii_case("application")
      && media.subtype().eq_ignore_ascii_case("json")
      && media.params().all(|param| {
        param.is_ok_and(|(name, value)| {
          !name.eq_ignore_ascii_case(b"charset") || value.eq_unescaped_ignore_ascii_case("utf-8")
        })
      })
  })
}

/// Whether the request states its credentials once and readably, or not at all.
fn has_readable_credentials(head: &RequestHead) -> bool {
  let mut values = head.headers("Authorization");
  match (values.next(), values.next()) {
    (None, _) => true,
    (Some(value), None) => auth::credentials(value).is_ok(),
    (Some(_), Some(_)) => false,
  }
}
