# graphql-http-proto

The GraphQL server as one Sans-I/O state machine per connection: GraphQL over HTTP, SSE,
graphql-transport-ws, multipart uploads and downloads, built over fulmar's protocol cores and
`graphql-proto`'s executor. It owns no I/O, no clock and no randomness. This crate is not published
(`publish = false`) until the owner decides to publish the machine, and until the `smear` facade
mounts it, an application that names `smear` beside it turns on `smear`'s `proto` and `bytes_1`
features: the machine turns on member features that the facade's feature fence pairs with those
two, and without them the fence refuses the graph.

What is here so far is a `Connection` that serves GraphQL over HTTP, with JSON results and as
server-sent events, for requests in JSON and in multipart forms. It stands for one socket: the
driver reports octets and times to it, and it says what to write, when to wake it and when to
close. Each request is a question to the application first, which answers with a principal. Its
content is read only then, and its operation runs under that principal.

A request can also turn the connection into a WebSocket that speaks graphql-transport-ws, without
compression. The question is then its `connection_init`. A client's id for an operation has at most
256 octets, and a longer one closes the socket with 4400. What the client sent is read before
anything is written to it, so its `complete` stops whatever it can still stop. Only a mutation that
has begun runs on, and its client hears nothing more of it. When the principal is revoked, when its
credential expires and when the server shuts down, the socket closes. A mutation that has begun is
finished first, for a bounded time, and nothing else is.

A mutation that has begun also runs on when its client goes, over HTTP and over a WebSocket alike,
for a bounded time. It has begun once `Connection::poll_resolve` has opened it. One that is read
together with its client's Close, or whose client goes before that call, never starts. The transport
does not wait for one that runs on. Files that had come whole can still be read then. Everything else
ends with its client.

A status says why an exchange ended. It never says how far a mutation got: a 400 behind a body that
broke, a 403 once the time of a revocation is over and a 500 once the time of a client is over can
each follow a mutation that ran, in part or whole. Only a result says that it was applied.
`Action::OpEnded` tells the application how it ended.

An application can add headers of its own to the answer of an operation, such as a cookie or a trace
id. `RequestContext::response_headers` hands out what adds them, to `Handler::begin` and to each
resolver, which can take it along and answer later. What the server states itself cannot be changed,
and each refusal is an error at the call. An event stream and a WebSocket take none, and that is
said to whoever asks, before anything is done. Once a principal is withdrawn no answer states any,
since one could be a cookie for the session that was withdrawn.

The JSON answer to a GET states `Cache-Control: no-store`, unless the application states a rule of
its own. A cache in front of the server cannot see whom a cookie names, and would give one client's
result to the next. So an answer that has an error in it or sets a cookie states `no-store` in the
place of the application's rule, whatever the method.

A request can bring files, as a multipart form with the parts `operations` and `map` in front. It
needs one of the fields that a page cannot make a browser send. Its operation starts once `map` is
read, and each file is handed to its reader as it comes, and as fast as the reader asks. What nobody
asks for in time, and a file that has more than one reader, goes to a spool of the driver's and is
replayed from there. So a resolver may read the files in any order, or leave them.

Under a path prefix of its own it serves files, whole or one range of one, with the preconditions of
RFC 9110. The application opens each target under the principal that asked for it. The octets come
through the machine piece by piece, or the driver puts them into the transport itself. A client can
tell a file that was cut from one that has ended.

## Principals and classes

An application sorts its principals into classes. A `ClassConfig` is one class: a schema, and the
budgets its operations are validated, estimated and executed within. A `SchemaSet` holds the
classes, and a principal names its own through `Principal::class`. An operation's document is
validated against the schema of one principal's class, and the operation then runs under that
principal, within that class's budgets. Its resolvers read the principal and the request's head from
a `RequestContext`.

## fulmar

The protocol cores come from the `fulmar` umbrella crate on crates.io, pinned as `=0.0.1` because
every 0.0.x release is semver-incompatible with the last. Everything of fulmar that may change under
its own performance work sits behind one adapter in `src/fulmar/`.

## Features

`std` is the default. `std` and `alloc` are independent tiers, and either one turns on the heap
code. With neither, the crate is `no_std` and holds only what needs no allocation. `serde`,
`introspection` and `assert-contracts` imply no tier.
