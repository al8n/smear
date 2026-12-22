# graphql-http-proto

The GraphQL server as one Sans-I/O state machine per connection: GraphQL over HTTP, SSE,
graphql-transport-ws, multipart uploads and downloads, built over fulmar's protocol cores and
`graphql-proto`'s executor. It owns no I/O, no clock and no randomness. This crate is not published
(`publish = false`) until the owner decides to publish the machine, and until the `smear` facade
mounts it, an application that names `smear` beside it turns on `smear`'s `proto` and `bytes_1`
features: the machine turns on member features that the facade's feature fence pairs with those
two, and without them the fence refuses the graph.

What is here so far is the connection and what a request's head decides alone. A `Connection` stands
for one socket: the driver reports octets and times to it, and it says what to write, when to wake
it and when to close. It answers the route, CORS, the method, the content type, the negotiation and a
request it has to refuse. A request it would run is answered `501 Not Implemented` until its content
is read and its operation executed.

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
