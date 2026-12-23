# smear-reactor

A GraphQL server over tokio or smol: queries and mutations over HTTP, subscriptions as event streams
and over WebSockets. The protocols are `graphql-http-proto`'s, a state machine that does no I/O.
This crate joins it to sockets, through `agnostic-net` and `agnostic-lite`. It is not published
(`publish = false`) until the owner decides to publish it.

A request can bring files, which resolvers read as streams, and the application can serve files
beside its GraphQL endpoint.

## An application

An application implements `AsyncHandler`: who is asking, and what each field is. An answer is there
at once or comes later, from a future of its own. `App` names its types, and `SchemaSet` holds its
schema for each class of principal.

```rust,ignore
use std::{sync::Arc, time::Duration};

use smear_reactor::{
  Answer, AsyncHandler, AuthRequest, Authorized, BoxFuture, Bytes, Denial, FieldCx, FieldError,
  FieldRequest, Options, Owned, RequestContext, Server, SourceAnswer, SourceField, Uploads,
  agnostic_net::{TcpListener as _, tokio::TcpListener},
  graphql_http_proto::{ClassConfig, SchemaSet},
  shutdown,
};

// The application's own: its `App`, with its values, their space and its principal.
use crate::shop::{Shop, ShopSpace, ShopValue, User, schema};

struct Handler;

impl AsyncHandler<Shop> for Handler {
  fn begin(&self, _: &RequestContext<Shop>, uploads: &Uploads) -> (ShopSpace, ShopValue) {
    // Its `custom_scalar` turns the number of an upload into the file, by `uploads.get(number)`.
    (ShopSpace::with(uploads.clone()), ShopValue::Root)
  }

  fn field(
    &self,
    cx: &mut FieldCx<'_, Bytes, ShopSpace, RequestContext<Shop>>,
    field: &FieldRequest<'_, 'static, Bytes, ShopValue, Owned<Bytes>>,
  ) -> Answer<ShopValue> {
    let user = cx.context().principal().clone();
    match field.name() {
      "name" => Answer::Now(Ok(ShopValue::Text(user.name))),
      "orders" => Answer::Later(Box::pin(async move { user.orders().await })),
      _ => Answer::Now(Err(FieldError::new("unknown field"))),
    }
  }

  fn source(
    &self,
    _: &mut FieldCx<'_, Bytes, ShopSpace, RequestContext<Shop>>,
    _: &SourceField<'_, 'static, Bytes, ShopValue, Owned<Bytes>>,
  ) -> SourceAnswer<ShopValue> {
    SourceAnswer::Now(Err(FieldError::new("there are no subscriptions")))
  }

  fn authenticate(
    &self,
    request: AuthRequest,
  ) -> BoxFuture<'static, Result<Authorized<User>, Denial>> {
    Box::pin(async move {
      // `User::of` matches on the input, and its last arm is `None`. So a way to sign in that it
      // does not know is refused, and nobody comes in by it as anonymous.
      let principal = User::of(request.input).await.ok_or(Denial::Forbidden)?;
      Ok(Authorized::new(principal))
    })
  }
}

#[tokio::main]
async fn main() -> Result<(), Box<dyn std::error::Error>> {
  let mut schemas = SchemaSet::new();
  User::set_class(schemas.insert(ClassConfig::new(Arc::new(schema()))));

  let listener = TcpListener::bind("127.0.0.1:8080").await?;
  let (trigger, stopped) = shutdown();
  tokio::spawn(async move {
    if tokio::signal::ctrl_c().await.is_ok() {
      trigger.trigger(Duration::from_secs(10));
    }
  });
  let server = Server::new(Options::new().resolve()?, Arc::new(schemas), Handler);
  server.serve(listener, stopped).await?;
  Ok(())
}
```

An application that names `smear` beside this crate turns on `smear`'s `proto` and `bytes_1`
features. The README of `graphql-http-proto` says why.

## Headers of its own

The code that runs an operation can add headers to its answer: a trace id where it begins, a cookie
where a field signs its client in.

```rust,ignore
fn begin(&self, cx: &RequestContext<Shop>, uploads: &Uploads) -> (ShopSpace, ShopValue) {
  if let Ok(headers) = cx.response_headers() {
    let _ = headers.insert("X-Trace-Id", trace_id());
  }
  (ShopSpace::with(uploads.clone()), ShopValue::Root)
}

/// The field `login`.
fn login(cx: &RequestContext<Shop>, name: String, password: String) -> Answer<ShopValue> {
  // A WebSocket and an event stream take no headers. That is known before anything is done.
  let Ok(headers) = cx.response_headers() else {
    return Answer::Now(Err(FieldError::new("sign in with a plain request")));
  };
  Answer::Later(Box::pin(async move {
    let session = Session::of(name, password).await?;
    // The cookie first. It is refused where the client has gone meanwhile, and then no session is
    // stored that nobody knows of.
    let cookie = format!("session={}; HttpOnly; Secure; SameSite=Lax", session.token());
    headers
      .append("Set-Cookie", cookie)
      .map_err(|_| FieldError::new("nobody waits for this session"))?;
    session.store().await?;
    Ok(ShopValue::Bool(true))
  }))
}
```

- **Store the session behind its cookie.** A mutation that has begun runs on when its client goes, so
  a login can be in the middle of its work then. If storing fails, the client has an error and a
  cookie that opens nothing.
- `Ok` says that the header stands in the answer, and not that the client reads it. So let a session
  that nobody uses expire.
- Every refusal is a `ResponseHeaderError` at the call: a name that the server states itself, a value
  that would split the response, more than the machine's `max_response_headers`, or a response that
  takes no more.
- A `Cache-Control` of yours takes the place of the `no-store` that a `GET` is answered with. In the
  place of yours, an answer that has an error in it or sets a cookie states `no-store`, whatever the
  method.
- A page of another origin reads a header only if `CorsPolicy::with_expose_graphql` lists it.

## Uploads

`UploadHandle::attach` gives the one reader of a file, a `Stream` of its octets. They come from the
client as fast as they are asked for. A file that nobody asks for within the machine's
`upload_wait_spool`, a second by default, is stored in the server's own directory, and its reader
cannot tell. So resolvers may read files in any order, or leave them. A mutation whose client is
gone still reads the files that had come whole.

The name of a file is the client's word. Never use it as a path.

## Downloads

A path under the machine's `download_prefix` is a download. `AsyncHandler::open_download` is asked
for it, with its raw target and the principal of its own request, and answers with a
`Representation` and a source: octets that the application gives piece by piece (`PullSource`), or a
`File` that the server reads by itself.

```rust,ignore
let length = file.metadata().map_err(|_| DownloadError::Failed)?.len();
let report = Representation::new("text/csv; charset=utf-8", Body::splice(length))
  .with_header("Content-Disposition", "attachment")
  .with_seekable(true);
Ok(Download::new(report, DownloadSource::File(file)))
```

**The target is the client's word.** Decode it by segment, and refuse `..`, `%2F` and `%00`, before
it goes near a file system.

## TLS

With the feature `tls-aws-lc-rs` (or `tls`, which is the same) or `tls-ring`, `Server::serve_tls`
serves the same over TLS, with a configuration of your own:

```rust,ignore
use std::sync::Arc;

use smear_reactor::tls::{provider, rustls::ServerConfig};

let config = ServerConfig::builder_with_provider(provider())
  .with_safe_default_protocol_versions()?
  .with_no_client_auth()
  .with_single_cert(certificates, key)?;
server.serve_tls(listener, Arc::new(config), stopped).await?;
```

- Use `builder_with_provider`. `ServerConfig::builder` panics where both providers are compiled in
  and none is installed.
- Offer `http/1.1` by ALPN, or nothing. A configuration that offers anything else is refused.
- Leave `max_early_data_size` at 0. Early data is not read here, and a configuration that accepts it
  is refused.
- The handshake counts as the wait for the first request, and `idle_timeout` bounds it.
- Under TLS a client's progress is seen by the record, 16,384 octets. With the defaults a client has
  to take two records in each window of 30 s, about 1,093 octets a second. A `rate_window` or a
  `write_stall_timeout` that is shorter than a record takes at `min_response_rate` cuts honest
  clients.
- At its end a connection waits for at most 5 s for a client that does not take the alert, and holds
  its place for that long. Over TCP alone there is nothing to wait for.

## What it holds to

- What a late loop finds in a socket is told to the machine before anything else, so a request that
  came in time is not cut off.
- One pass of a connection's loop resolves at most 128 fields, whatever an operation asks for. One
  poll makes at most 16 passes, and ends behind a pass that resolved as many.
- Whatever a connection started ends with it: its tasks, and its place under the limits.
- A panic of the application never costs the server. In a field, in a subscription's source or in
  what they answer it costs that field or stream. In `begin`, in the application's own `App` types
  and in `event` for a connection it costs the connection, with a mutation that has begun on it.
- Who a request runs as is the application's answer. This crate carries it and builds none.

## Limits

| Option | Default |
|---|---|
| `with_max_connections` | 10,000 |
| `with_max_connections_per_address` | 256 |
| `with_max_refusing` | 64 |
| `with_refusing_timeout` | 2 s |
| `with_spool_total` | 16 GiB |
| `with_spool_share` | 4 GiB |
| `with_spool_dir` | the system's temporary directory |
| `with_splice_copy_buffer` | 64 KiB |

A client over the first two is answered 503, and one over the third is closed without an answer.

The two sizes are how much of the disk uploads may take, in total and for all principals with one
`share_key`. `with_machine` takes the options of each connection, its timeouts and the sizes it
reads.

## For an operator

- **Addresses.** Behind a proxy every client has the proxy's address, so raise
  `max_connections_per_address` there. An IPv6 client is counted by the first 64 bits of its
  address.
- **Descriptors.** Raise the process's limit of descriptors above twice `max_connections`, by what
  the application itself opens: a connection can have its socket and one file, which it stores or
  serves. Each reader of a stored file has that one open while it reads, and `max_refusing` more
  sockets are answered 503. When the limit is reached the server accepts nothing until a connection
  ends. It tells the application so, with `ServerEvent::AcceptFailed`, and tries again every second.
- **Stopping.** `ShutdownTrigger::trigger` closes the listener at once and gives what runs a grace.
  A trigger that is dropped stops nothing. A `serve` that is dropped closes the listener, and its
  connections run on to their own ends.
- **`serve` returns once every file is let go of.** A reader in the middle of a stored file holds
  it, so an application that keeps readers beyond their operations keeps `serve` too.
- **The disk.** The directory is `smear-spool-<process>-<time>-<digits>`, and is gone when `serve`
  returns. A process that is killed leaves it, with up to `spool_total` in it. Linux deletes such a
  thing from `/tmp` where `systemd-tmpfiles` runs, macOS cleans its temporary directories by itself,
  and Windows does so only where Storage Sense is on. Nothing here cleans up behind an earlier
  process. A temporary directory in memory (`tmpfs`) stores uploads in memory.
- **Who may read it.** On Unix the directory has the mode 0700 and each file 0600. Elsewhere they
  have what `spool_dir` gives them, so choose one that is the server's own. The octets are not
  encrypted.
- **Without uploads** (`max_uploads` at 0 in the machine's options) there is no directory.
- **Execution has no deadline of its own.** A resolver that never answers holds its connection, and
  its place under the limits, for as long as the client stays. Once the client has closed its side
  alone, an operation over HTTP has `abandoned_timeout`, 30 s. Once the client is gone everything
  ends but a mutation that has begun, which has `drain_timeout`, 30 s. A time longer than the clock
  can count is no limit at all. Nothing bounds `authenticate`, whatever the client does: put a time
  of your own around what it awaits.

## Features

- `tokio` (default) and `smol`: the runtimes.
- `tls-aws-lc-rs` (also `tls`) and `tls-ring`: TLS, by which provider of cryptography.
- `serde`: `Options` as configuration.
