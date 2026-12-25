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

  /// The same, and no request can follow it.
  const fn last(status: Status) -> Self {
    let mut refused = Self::of(status);
    refused.close = true;
    refused
  }

  pub(crate) const fn with_field(status: Status, name: &'static str, value: &'static str) -> Self {
    let mut refused = Self::of(status);
    refused.field = Some(Field {
      name,
      value: value.as_bytes(),
    });
    refused
  }

  pub(crate) const fn answer(&self) -> Answer<'static> {
    let mut answer = Answer::bare(self.status);
    answer.field = self.field;
    answer.close = self.close;
    answer
  }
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

/// Whether a script sent the request, and not a page that had a browser send it. A script needs a
/// preflight to send one of the fields that prove it.
fn is_proven(head: &RequestHead, options: &Options) -> bool {
  options
    .csrf_headers()
    .iter()
    .any(|name| head.header(name.as_str()).is_some())
}

/// How a request says what it wants.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Posted {
  Json,
  /// As a multipart form.
  Form,
}

/// Reads what the content of a POST is, or refuses one that cannot be a request within its limit.
fn judge_content(
  head: &RequestHead,
  content: Content,
  options: &Options,
) -> Result<Posted, Refused> {
  let posted = if is_json(head) {
    Posted::Json
  } else if is_form(head) {
    Posted::Form
  } else {
    return Err(Refused::of(Status::UNSUPPORTED_MEDIA_TYPE));
  };
  let coded = head
    .headers("Content-Encoding")
    .flat_map(list_elements)
    .any(|coding| !coding.eq_ignore_ascii_case(b"identity"));
  if coded {
    return Err(Refused::with_field(
      Status::UNSUPPORTED_MEDIA_TYPE,
      "Accept-Encoding",
      "identity",
    ));
  }
  let limit = match posted {
    Posted::Json => options.plain_body_max(),
    Posted::Form => {
      // Any page can have a browser send a form, with the user's cookies and without a preflight.
      if !is_proven(head, options) {
        return Err(Refused::of(Status::BAD_REQUEST));
      }
      options.upload_total_max()
    }
  };
  match content {
    Content::Counted(declared) if declared.get() > limit => Err(Refused {
      event: Some(Event::LimitHit {
        limit: LimitKind::RequestBody,
      }),
      ..Refused::last(Status::CONTENT_TOO_LARGE)
    }),
    Content::None | Content::Counted(_) | Content::Chunked => Ok(posted),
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

/// Whether the content is `multipart/form-data`, stated once. Whether it has a boundary, the parser
/// says.
fn is_form(head: &RequestHead) -> bool {
  let mut values = head.headers("Content-Type");
  let (Some(value), None) = (values.next(), values.next()) else {
    return false;
  };
  media_type(value).is_ok_and(|media| {
    media.ty().eq_ignore_ascii_case("multipart")
      && media.subtype().eq_ignore_ascii_case("form-data")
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
