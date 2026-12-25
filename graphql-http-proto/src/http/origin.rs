//! Which origins may read a response, and what the response tells their browsers.

use std::{
  boxed::Box,
  string::{String, ToString},
};

use ::fulmar::proto::http_semantics::grammar::list_elements;

use crate::{
  AllowedOrigins, CorsPolicy, HeaderName, Origin, RequestHead,
  http::{route::Route, status::FieldList},
};

/// What a request's `Origin` comes to under the policy.
#[derive(Clone, PartialEq, Eq, Debug)]
pub(crate) enum Admission {
  /// The request names no origin.
  Absent,
  /// The origin may read the response.
  Allowed(Allowed),
  /// The origin is not allowed, or there is more than one.
  Refused,
}

/// How a response names the origin it allows.
#[derive(Clone, PartialEq, Eq, Debug)]
pub(crate) enum Allowed {
  /// Every origin is allowed, and what the client sent is never written back.
  Any,
  /// The origin as the client sent it.
  Sent(Box<[u8]>),
}

/// Reads the request's `Origin` under `policy`.
pub(crate) fn admit(head: &RequestHead, policy: &CorsPolicy) -> Admission {
  let mut values = head.headers("Origin");
  let Some(value) = values.next() else {
    return Admission::Absent;
  };
  if values.next().is_some() {
    return Admission::Refused;
  }
  match policy.allowed_origins() {
    AllowedOrigins::Any => Admission::Allowed(Allowed::Any),
    AllowedOrigins::List { origins, null } => {
      let listed = if value == b"null" {
        *null
      } else {
        core::str::from_utf8(value)
          .ok()
          .and_then(|value| Origin::new(value).ok())
          .is_some_and(|origin| origins.contains(&origin))
      };
      if listed {
        Admission::Allowed(Allowed::Sent(Box::from(value)))
      } else {
        Admission::Refused
      }
    }
  }
}

/// What a response tells a browser whose origin is allowed.
#[derive(Clone, PartialEq, Eq, Debug)]
pub(crate) struct Cors {
  allowed: Allowed,
  credentials: bool,
  answer: CorsAnswer,
}

/// The part that differs between a preflight and any other request.
#[derive(Clone, PartialEq, Eq, Debug)]
enum CorsAnswer {
  Preflight {
    methods: &'static str,
    /// The names the client asked for.
    headers: String,
    /// In seconds.
    max_age: String,
  },
  Response {
    /// The names of the fields a page may read.
    exposed: String,
  },
}

impl Cors {
  /// For a response that is no preflight's.
  pub(crate) fn response(allowed: Allowed, route: Route, policy: &CorsPolicy) -> Self {
    let names = match route {
      Route::Graphql => policy.expose_graphql(),
      Route::Download => policy.expose_downloads(),
    };
    let mut exposed = String::new();
    for name in names {
      list(&mut exposed, name.as_str());
    }
    Self {
      allowed,
      credentials: policy.allow_credentials(),
      answer: CorsAnswer::Response { exposed },
    }
  }

  /// For a preflight, or `None` when it asks for a method or a field that is not allowed.
  pub(crate) fn preflight(
    allowed: Allowed,
    head: &RequestHead,
    route: Route,
    policy: &CorsPolicy,
  ) -> Option<Self> {
    let methods = route.methods();
    let served = head
      .headers("Access-Control-Request-Method")
      .all(|asked| methods.iter().any(|method| method.as_bytes() == asked));
    if !served {
      return None;
    }
    let mut headers = String::new();
    for value in head.headers("Access-Control-Request-Headers") {
      for asked in list_elements(value) {
        // A name that is no token is in no list, since the list holds only tokens.
        let asked = core::str::from_utf8(asked).ok()?;
        if !is_allowed(asked, policy.allowed_headers()) {
          return None;
        }
        list(&mut headers, asked);
      }
    }
    Some(Self {
      allowed,
      credentials: policy.allow_credentials(),
      answer: CorsAnswer::Preflight {
        methods: route.methods_value(),
        headers,
        max_age: policy.max_age().as_secs().to_string(),
      },
    })
  }

  /// Appends the fields, in their one order.
  pub(crate) fn write<'f>(&'f self, fields: &mut FieldList<'f>) {
    let origin: &[u8] = match &self.allowed {
      Allowed::Any => b"*",
      Allowed::Sent(origin) => origin,
    };
    fields.push(("Access-Control-Allow-Origin", origin));
    if self.credentials {
      fields.push(("Access-Control-Allow-Credentials", b"true"));
    }
    match &self.answer {
      CorsAnswer::Preflight {
        methods,
        headers,
        max_age,
      } => {
        fields.push(("Access-Control-Allow-Methods", methods.as_bytes()));
        if !headers.is_empty() {
          fields.push(("Access-Control-Allow-Headers", headers.as_bytes()));
        }
        fields.push(("Access-Control-Max-Age", max_age.as_bytes()));
      }
      CorsAnswer::Response { exposed } => {
        if !exposed.is_empty() {
          fields.push(("Access-Control-Expose-Headers", exposed.as_bytes()));
        }
      }
    }
  }
}

/// Whether `name` is in `names`, in any case.
fn is_allowed(name: &str, names: &[HeaderName]) -> bool {
  names
    .iter()
    .any(|allowed| allowed.as_str().eq_ignore_ascii_case(name))
}

/// Appends `name` to a comma-separated list.
fn list(names: &mut String, name: &str) {
  if !names.is_empty() {
    names.push_str(", ");
  }
  names.push_str(name);
}
