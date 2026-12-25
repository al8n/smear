//! What a request's head decides alone.

use ::fulmar::proto::{
  h1::Version,
  http_semantics::{auth, grammar::list_elements, media::media_type},
};

use crate::{
  DownloadMethod, Event, LimitKind, Options, RequestHead, ResponseMedia,
  http::{
    exchange::{Content, expectations},
    negotiate::{Media, negotiate},
    origin::{Admission, Cors, admit},
    route::Route,
    status::{Answer, Field, ReplyHead, Status, vary},
  },
  ws::upgrade,
};

/// What a head decides.
#[derive(Clone, PartialEq, Eq, Debug)]
pub(crate) struct Decision {
  /// What every answer to the request states.
  pub(crate) reply: ReplyHead,
  /// What the request asks for, or the answer to one that is refused.
  pub(crate) verdict: Result<Asks, Refused>,
}

/// What a request that is not refused asks for.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum Asks {
  /// The answer to a GraphQL request, in this.
  Graphql(Media),
  /// The same, sent as a multipart form.
  Form(Media),
  /// What a target under the download prefix names.
  Download(DownloadMethod),
  /// A WebSocket.
  WebSocket {
    /// Whether the client offers to speak graphql-transport-ws on it.
    speaks: bool,
  },
}

impl Asks {
  /// What an answer of the machine's own is written in. Only a GraphQL request says so itself.
  pub(crate) const fn media(self) -> Media {
    match self {
      Self::Graphql(media) | Self::Form(media) => media,
      Self::Download(_) | Self::WebSocket { .. } => Media::Json(ResponseMedia::Json),
    }
  }
}

/// The answer to a request that its head alone refuses. It has no body and nothing of the
/// application's, so it keeps less than an [`Answer`].
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) struct Refused {
  status: Status,
  field: Option<Field<'static>>,
  /// No request can follow it.
  close: bool,
  /// What to tell the driver beside the answer.
  pub(crate) event: Option<Event>,
}

impl Refused {
  pub(crate) const fn of(status: Status) -> Self {
    Self {
      status,
      field: None,
      close: false,
      event: None,
    }
  }

  pub(crate) const fn with_field(status: Status, name: &'static str, value: &'static str) -> Self {
    let mut refused = Self::of(status);
    refused.field = Some(Field {
      name,
      value: value.as_bytes(),
    });
    refused
  }

/// Decides the request of `head`, whose content is framed as `content`. The first step that answers
/// wins. A `refusing` connection serves nothing.
pub(crate) fn decide(
  head: &RequestHead,
  version: Version,
  content: Content,
  options: &Options,
  refusing: bool,
) -> Decision {
  if refusing {
    return unrouted(Refused::last(Status::SERVICE_UNAVAILABLE));
  }
  let Some(route) = Route::of(head.path_and_query(), options) else {
    return unrouted(Refused::of(Status::NOT_FOUND));
  };
  // A WebSocket has a list of origins of its own, so its request is told apart before the origin is
  // looked at. CORS is no part of its answer.
  if route == Route::Graphql && upgrade::asks_for_a_socket(head, version) {
    return Decision {
      reply: ReplyHead {
        vary: Some(vary(route, false)),
        cors: None,
      },
      verdict: upgrade::judge(head, content, options).map(|speaks| Asks::WebSocket { speaks }),
    };
  }
  let policy = options.cors();
  // A browser names its origin on every preflight, so one without is an `OPTIONS` like any other.
  let preflight = head.method() == "OPTIONS"
    && head.header("Origin").is_some()
    && head.header("Access-Control-Request-Method").is_some();
  let routed = |verdict: Result<Asks, Refused>, cors: Option<Cors>| Decision {
    reply: ReplyHead {
      vary: Some(vary(route, preflight)),
      cors,
    },
    verdict,
  };
  let allowed = match admit(head, policy) {
    Admission::Refused => return routed(Err(Refused::of(Status::FORBIDDEN)), None),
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
    return routed(Err(Refused::of(status)), cors);
  }
  routed(
    judge(head, content, route, options),
    allowed.map(|allowed| Cors::response(allowed, route, policy)),
  )
}

/// The answer to a request that named no route, or was not asked for one.
const fn unrouted(refused: Refused) -> Decision {
  Decision {
    reply: ReplyHead {
      vary: None,
      cors: None,
    },
    verdict: Err(refused),
  }
}

/// Decides a request to `route` that its origin may make.
fn judge(
  head: &RequestHead,
  content: Content,
  route: Route,
  options: &Options,
) -> Result<Asks, Refused> {
  let method = head.method();
  if method == "OPTIONS" {
    return Err(Refused::with_field(
      Status::NO_CONTENT,
      "Allow",
      route.allow_value(),
    ));
  }
  if !route.methods().contains(&method) {
    return Err(Refused::with_field(
      Status::METHOD_NOT_ALLOWED,
      "Allow",
      route.allow_value(),
    ));
  }
  if expectations(head).has_other() {
    return Err(Refused::of(Status::EXPECTATION_FAILED));
  }
  if route == Route::Download {
    if !has_readable_credentials(head) {
      return Err(Refused::of(Status::BAD_REQUEST));
    }
    return Ok(Asks::Download(if method == "HEAD" {
      DownloadMethod::Head
    } else {
      DownloadMethod::Get
    }));
  }
  let posted = if method == "POST" {
    judge_content(head, content, options)?
  } else {
    if options.csrf_on_get() && !is_proven(head, options) {
      return Err(Refused::of(Status::BAD_REQUEST));
    }
    Posted::Json
  };
  let Some(media) = negotiate(head, options.absent_accept()) else {
    return Err(Refused::with_field(
      Status::NOT_ACCEPTABLE,
      "Accept",
      "application/graphql-response+json; charset=utf-8, application/json; charset=utf-8",
    ));
  };
  if !has_readable_credentials(head) {
    return Err(Refused::of(Status::BAD_REQUEST));
  }
  Ok(match posted {
    Posted::Json => Asks::Graphql(media),
    Posted::Form => Asks::Form(media),
  })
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
pub(crate) fn has_readable_credentials(head: &RequestHead) -> bool {
  let mut values = head.headers("Authorization");
  match (values.next(), values.next()) {
    (None, _) => true,
    (Some(value), None) => auth::credentials(value).is_ok(),
    (Some(_), Some(_)) => false,
  }
}
