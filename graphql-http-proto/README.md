# graphql-http-proto

The GraphQL server as one Sans-I/O state machine per connection: GraphQL over HTTP, SSE,
graphql-transport-ws, multipart uploads and downloads, built over fulmar's protocol cores and
`graphql-proto`'s executor. It owns no I/O, no clock and no randomness. This crate is not published
(`publish = false`) until the owner decides to publish the machine, and until the `smear` facade
mounts it, an application that names `smear` beside it turns on `smear`'s `proto` and `bytes_1`
features: the machine turns on member features that the facade's feature fence pairs with those
two, and without them the fence refuses the graph.

What is here so far is a `Connection` that serves GraphQL over HTTP, with JSON results and as
server-sent events. It stands for one socket: the driver reports octets and times to it, and it says
what to write, when to wake it and when to close. Each request is a question to the application
first, which answers with a principal. Its content is read only then, and its operation runs under
that principal.

A request can also turn the connection into a WebSocket that speaks graphql-transport-ws, without
compression. The question is then its `connection_init`. What the client sent is read before
anything is written to it, so its `complete` stops whatever it can still stop. Only a mutation that
has begun runs on, and its client hears nothing more of it. When the principal is revoked, when its
credential expires and when the server shuts down, the socket closes. A mutation that has begun is
finished first, for a bounded time, and nothing else is.

A mutation that has begun also runs on when its client goes, over HTTP and over a WebSocket alike,
for a bounded time. The transport does not wait for it. Everything else ends with its client.

A request can bring files, as a multipart form with the parts `operations` and `map` in front. It
needs one of the fields that a page cannot make a browser send. Its operation starts once `map` is
read, and each file is handed to its reader as it comes, and as fast as the reader asks.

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
