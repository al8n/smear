# smear-reactor

The async driver for smear's GraphQL server machine, `graphql-http-proto`, over tokio or smol
through `agnostic-net` and `agnostic-lite`. The machine does no I/O: it says what it wants, octets,
a deadline or an action, and is told what happened. This crate joins it to a socket. It is not
published (`publish = false`) until the owner decides to publish it.

What is here so far is the options, the signal that stops a server, and the loop of one connection,
which no server calls yet.

## The loop

- The socket is served before anything else in a pass. The machine judges its deadlines at the time
  of each call, so what a late loop finds in the socket is told first.
- One poll resolves at most 128 fields, whatever an operation asks for.
- An octet counts as written once it was flushed.
- The socket closes when the transport is over, and the task ends when the machine is finished. A
  mutation that has begun runs to its result although its client is gone, for a bounded time.
- Who a request runs as is the application's answer. The driver carries it and builds none.

## Features

- `tokio` (default) and `smol`: the runtimes.
- `serde`: `Options` as configuration.
