<div align="center">
<h1>Smear</h1>
</div>
<div align="center">

A zero-copy lexer, parser, validator, and Sans-I/O execution core for standard GraphQL, built out of reusable combinators so the same machinery serves GraphQL-like DSLs.

[<img alt="github" src="https://img.shields.io/badge/github-al8n/smear-8da0cb?style=for-the-badge&logo=Github" height="22">][Github-url]
<img alt="LoC" src="https://img.shields.io/endpoint?url=https%3A%2F%2Fgist.githubusercontent.com%2Fal8n%2F327b2a8aef9003246e45c6e47fe63937%2Fraw%2Fsmear" height="22">
[<img alt="Build" src="https://img.shields.io/github/actions/workflow/status/al8n/smear/ci.yml?logo=Github-Actions&style=for-the-badge" height="22">][CI-url]
[<img alt="codecov" src="https://img.shields.io/codecov/c/gh/al8n/smear?style=for-the-badge&token=6R3QFWRWHL&logo=codecov" height="22">][codecov-url]

[<img alt="docs.rs" src="https://img.shields.io/badge/docs.rs-smear-66c2a5?style=for-the-badge&labelColor=555555&logo=data:image/svg+xml;base64,PHN2ZyByb2xlPSJpbWciIHhtbG5zPSJodHRwOi8vd3d3LnczLm9yZy8yMDAwL3N2ZyIgdmlld0JveD0iMCAwIDUxMiA1MTIiPjxwYXRoIGZpbGw9IiNmNWY1ZjUiIGQ9Ik00ODguNiAyNTAuMkwzOTIgMjE0VjEwNS41YzAtMTUtOS4zLTI4LjQtMjMuNC0zMy43bC0xMDAtMzcuNWMtOC4xLTMuMS0xNy4xLTMuMS0yNS4zIDBsLTEwMCAzNy41Yy0xNC4xIDUuMy0yMy40IDE4LjctMjMuNCAzMy43VjIxNGwtOTYuNiAzNi4yQzkuMyAyNTUuNSAwIDI2OC45IDAgMjgzLjlWMzk0YzAgMTMuNiA3LjcgMjYuMSAxOS45IDMyLjJsMTAwIDUwYzEwLjEgNS4xIDIyLjEgNS4xIDMyLjIgMGwxMDMuOS01MiAxMDMuOSA1MmMxMC4xIDUuMSAyMi4xIDUuMSAzMi4yIDBsMTAwLTUwYzEyLjItNi4xIDE5LjktMTguNiAxOS45LTMyLjJWMjgzLjljMC0xNS05LjMtMjguNC0yMy40LTMzLjd6TTM1OCAyMTQuOGwtODUgMzEuOXYtNjguMmw4NS0zN3Y3My4zek0xNTQgMTA0LjFsMTAyLTM4LjIgMTAyIDM4LjJ2LjZsLTEwMiA0MS40LTEwMi00MS40di0uNnptODQgMjkxLjFsLTg1IDQyLjV2LTc5LjFsODUtMzguOHY3NS40em0wLTExMmwtMTAyIDQxLjQtMTAyLTQxLjR2LS42bDEwMi0zOC4yIDEwMiAzOC4ydi42em0yNDAgMTEybC04NSA0Mi41di03OS4xbDg1LTM4Ljh2NzUuNHptMC0xMTJsLTEwMiA0MS40LTEwMi00MS40di0uNmwxMDItMzguMiAxMDIgMzguMnYuNnoiPjwvcGF0aD48L3N2Zz4K" height="20">][doc-url]
[<img alt="crates.io" src="https://img.shields.io/crates/v/smear?style=for-the-badge&logo=data:image/svg+xml;base64,PD94bWwgdmVyc2lvbj0iMS4wIiBlbmNvZGluZz0iaXNvLTg4NTktMSI/Pg0KPCEtLSBHZW5lcmF0b3I6IEFkb2JlIElsbHVzdHJhdG9yIDE5LjAuMCwgU1ZHIEV4cG9ydCBQbHVnLUluIC4gU1ZHIFZlcnNpb246IDYuMDAgQnVpbGQgMCkgIC0tPg0KPHN2ZyB2ZXJzaW9uPSIxLjEiIGlkPSJMYXllcl8xIiB4bWxucz0iaHR0cDovL3d3dy53My5vcmcvMjAwMC9zdmciIHhtbG5zOnhsaW5rPSJodHRwOi8vd3d3LnczLm9yZy8xOTk5L3hsaW5rIiB4PSIwcHgiIHk9IjBweCINCgkgdmlld0JveD0iMCAwIDUxMiA1MTIiIHhtbDpzcGFjZT0icHJlc2VydmUiPg0KPGc+DQoJPGc+DQoJCTxwYXRoIGQ9Ik0yNTYsMEwzMS41MjgsMTEyLjIzNnYyODcuNTI4TDI1Niw1MTJsMjI0LjQ3Mi0xMTIuMjM2VjExMi4yMzZMMjU2LDB6IE0yMzQuMjc3LDQ1Mi41NjRMNzQuOTc0LDM3Mi45MTNWMTYwLjgxDQoJCQlsMTU5LjMwMyw3OS42NTFWNDUyLjU2NHogTTEwMS44MjYsMTI1LjY2MkwyNTYsNDguNTc2bDE1NC4xNzQsNzcuMDg3TDI1NiwyMDIuNzQ5TDEwMS44MjYsMTI1LjY2MnogTTQzNy4wMjYsMzcyLjkxMw0KCQkJbC0xNTkuMzAzLDc5LjY1MVYyNDAuNDYxbDE1OS4zMDMtNzkuNjUxVjM3Mi45MTN6IiBmaWxsPSIjRkZGIi8+DQoJPC9nPg0KPC9nPg0KPGc+DQo8L2c+DQo8Zz4NCjwvZz4NCjxnPg0KPC9nPg0KPGc+DQo8L2c+DQo8Zz4NCjwvZz4NCjxnPg0KPC9nPg0KPGc+DQo8L2c+DQo8Zz4NCjwvZz4NCjxnPg0KPC9nPg0KPGc+DQo8L2c+DQo8Zz4NCjwvZz4NCjxnPg0KPC9nPg0KPGc+DQo8L2c+DQo8Zz4NCjwvZz4NCjxnPg0KPC9nPg0KPC9zdmc+DQo=" height="22">][crates-url]
[<img alt="crates.io" src="https://img.shields.io/crates/d/smear?color=critical&logo=data:image/svg+xml;base64,PD94bWwgdmVyc2lvbj0iMS4wIiBzdGFuZGFsb25lPSJubyI/PjwhRE9DVFlQRSBzdmcgUFVCTElDICItLy9XM0MvL0RURCBTVkcgMS4xLy9FTiIgImh0dHA6Ly93d3cudzMub3JnL0dyYXBoaWNzL1NWRy8xLjEvRFREL3N2ZzExLmR0ZCI+PHN2ZyB0PSIxNjQ1MTE3MzMyOTU5IiBjbGFzcz0iaWNvbiIgdmlld0JveD0iMCAwIDEwMjQgMTAyNCIgdmVyc2lvbj0iMS4xIiB4bWxucz0iaHR0cDovL3d3dy53My5vcmcvMjAwMC9zdmciIHAtaWQ9IjM0MjEiIGRhdGEtc3BtLWFuY2hvci1pZD0iYTMxM3guNzc4MTA2OS4wLmkzIiB3aWR0aD0iNDgiIGhlaWdodD0iNDgiIHhtbG5zOnhsaW5rPSJodHRwOi8vd3d3LnczLm9yZy8xOTk5L3hsaW5rIj48ZGVmcz48c3R5bGUgdHlwZT0idGV4dC9jc3MiPjwvc3R5bGU+PC9kZWZzPjxwYXRoIGQ9Ik00NjkuMzEyIDU3MC4yNHYtMjU2aDg1LjM3NnYyNTZoMTI4TDUxMiA3NTYuMjg4IDM0MS4zMTIgNTcwLjI0aDEyOHpNMTAyNCA2NDAuMTI4QzEwMjQgNzgyLjkxMiA5MTkuODcyIDg5NiA3ODcuNjQ4IDg5NmgtNTEyQzEyMy45MDQgODk2IDAgNzYxLjYgMCA1OTcuNTA0IDAgNDUxLjk2OCA5NC42NTYgMzMxLjUyIDIyNi40MzIgMzAyLjk3NiAyODQuMTYgMTk1LjQ1NiAzOTEuODA4IDEyOCA1MTIgMTI4YzE1Mi4zMiAwIDI4Mi4xMTIgMTA4LjQxNiAzMjMuMzkyIDI2MS4xMkM5NDEuODg4IDQxMy40NCAxMDI0IDUxOS4wNCAxMDI0IDY0MC4xOTJ6IG0tMjU5LjItMjA1LjMxMmMtMjQuNDQ4LTEyOS4wMjQtMTI4Ljg5Ni0yMjIuNzItMjUyLjgtMjIyLjcyLTk3LjI4IDAtMTgzLjA0IDU3LjM0NC0yMjQuNjQgMTQ3LjQ1NmwtOS4yOCAyMC4yMjQtMjAuOTI4IDIuOTQ0Yy0xMDMuMzYgMTQuNC0xNzguMzY4IDEwNC4zMi0xNzguMzY4IDIxNC43MiAwIDExNy45NTIgODguODMyIDIxNC40IDE5Ni45MjggMjE0LjRoNTEyYzg4LjMyIDAgMTU3LjUwNC03NS4xMzYgMTU3LjUwNC0xNzEuNzEyIDAtODguMDY0LTY1LjkyLTE2NC45MjgtMTQ0Ljk2LTE3MS43NzZsLTI5LjUwNC0yLjU2LTUuODg4LTMwLjk3NnoiIGZpbGw9IiNmZmZmZmYiIHAtaWQ9IjM0MjIiIGRhdGEtc3BtLWFuY2hvci1pZD0iYTMxM3guNzc4MTA2OS4wLmkwIiBjbGFzcz0iIj48L3BhdGg+PC9zdmc+&style=for-the-badge" height="22">][crates-url]
<img alt="license" src="https://img.shields.io/badge/License-Apache%202.0/MIT-blue.svg?style=for-the-badge&fontColor=white&logoColor=f5c076&logo=data:image/svg+xml;base64,PCFET0NUWVBFIHN2ZyBQVUJMSUMgIi0vL1czQy8vRFREIFNWRyAxLjEvL0VOIiAiaHR0cDovL3d3dy53My5vcmcvR3JhcGhpY3MvU1ZHLzEuMS9EVEQvc3ZnMTEuZHRkIj4KDTwhLS0gVXBsb2FkZWQgdG86IFNWRyBSZXBvLCB3d3cuc3ZncmVwby5jb20sIFRyYW5zZm9ybWVkIGJ5OiBTVkcgUmVwbyBNaXhlciBUb29scyAtLT4KPHN2ZyBmaWxsPSIjZmZmZmZmIiBoZWlnaHQ9IjgwMHB4IiB3aWR0aD0iODAwcHgiIHZlcnNpb249IjEuMSIgaWQ9IkNhcGFfMSIgeG1sbnM9Imh0dHA6Ly93d3cudzMub3JnLzIwMDAvc3ZnIiB4bWxuczp4bGluaz0iaHR0cDovL3d3dy53My5vcmcvMTk5OS94bGluayIgdmlld0JveD0iMCAwIDI3Ni43MTUgMjc2LjcxNSIgeG1sOnNwYWNlPSJwcmVzZXJ2ZSIgc3Ryb2tlPSIjZmZmZmZmIj4KDTxnIGlkPSJTVkdSZXBvX2JnQ2FycmllciIgc3Ryb2tlLXdpZHRoPSIwIi8+Cg08ZyBpZD0iU1ZHUmVwb190cmFjZXJDYXJyaWVyIiBzdHJva2UtbGluZWNhcD0icm91bmQiIHN0cm9rZS1saW5lam9pbj0icm91bmQiLz4KDTxnIGlkPSJTVkdSZXBvX2ljb25DYXJyaWVyIj4gPGc+IDxwYXRoIGQ9Ik0xMzguMzU3LDBDNjIuMDY2LDAsMCw2Mi4wNjYsMCwxMzguMzU3czYyLjA2NiwxMzguMzU3LDEzOC4zNTcsMTM4LjM1N3MxMzguMzU3LTYyLjA2NiwxMzguMzU3LTEzOC4zNTcgUzIxNC42NDgsMCwxMzguMzU3LDB6IE0xMzguMzU3LDI1OC43MTVDNzEuOTkyLDI1OC43MTUsMTgsMjA0LjcyMywxOCwxMzguMzU3UzcxLjk5MiwxOCwxMzguMzU3LDE4IHMxMjAuMzU3LDUzLjk5MiwxMjAuMzU3LDEyMC4zNTdTMjA0LjcyMywyNTguNzE1LDEzOC4zNTcsMjU4LjcxNXoiLz4gPHBhdGggZD0iTTE5NC43OTgsMTYwLjkwM2MtNC4xODgtMi42NzctOS43NTMtMS40NTQtMTIuNDMyLDIuNzMyYy04LjY5NCwxMy41OTMtMjMuNTAzLDIxLjcwOC0zOS42MTQsMjEuNzA4IGMtMjUuOTA4LDAtNDYuOTg1LTIxLjA3OC00Ni45ODUtNDYuOTg2czIxLjA3Ny00Ni45ODYsNDYuOTg1LTQ2Ljk4NmMxNS42MzMsMCwzMC4yLDcuNzQ3LDM4Ljk2OCwyMC43MjMgYzIuNzgyLDQuMTE3LDguMzc1LDUuMjAxLDEyLjQ5NiwyLjQxOGM0LjExOC0yLjc4Miw1LjIwMS04LjM3NywyLjQxOC0xMi40OTZjLTEyLjExOC0xNy45MzctMzIuMjYyLTI4LjY0NS01My44ODItMjguNjQ1IGMtMzUuODMzLDAtNjQuOTg1LDI5LjE1Mi02NC45ODUsNjQuOTg2czI5LjE1Miw2NC45ODYsNjQuOTg1LDY0Ljk4NmMyMi4yODEsMCw0Mi43NTktMTEuMjE4LDU0Ljc3OC0zMC4wMDkgQzIwMC4yMDgsMTY5LjE0NywxOTguOTg1LDE2My41ODIsMTk0Ljc5OCwxNjAuOTAzeiIvPiA8L2c+IDwvZz4KDTwvc3ZnPg==" height="22">


</div>

## Overview

**Smear** is a next-generation GraphQL implementation for Rust, built I/O-free from the bottom up.
Today that means a zero-copy **lexer**, a **parser** that produces either a plain AST or a lossless
CST, a **validator** for the draft specification's type-system and executable-document rules, and a
Sans-I/O **executor**, behind the non-default `proto` feature, for queries, serial mutations and
subscriptions. It returns a response tree that `smear::json` writes as §7.2.1 JSON. Behind the
non-default `analysis` feature, an **analyzer** resolves GraphQLx schemas into a model that a
compiler or a code generator reads, and checks them against smear's own rules and the rules GraphQLx
shares with GraphQL. Everything above the lexer is built from reusable combinators, so the same
machinery serves standard GraphQL and GraphQL-like DSLs — GraphQLx, the extended dialect that ships
alongside, is one of those DSLs rather than a special case.

*Next generation* is a claim about what smear does **not** decide for you. Today's Rust GraphQL
libraries each settle three things on their users' behalf: the **string type**, because the parser's
entry point takes `&str`; the **control flow**, because you register resolvers and an executor calls
them; and the **shape of a resolved value**, because the executor defines a `Value` enum to hold it.
Each of those is a reasonable default, and each of them is the kind of default you cannot change
afterwards. Smear declines all three.

**I/O-free is the mechanism, not a euphemism for unfinished.** Nothing here opens a socket, spawns a
task, or decides how you allocate; every layer is a library you call rather than a framework that
calls you. That constraint is why the parser is generic over the source representation instead of
taking `&str`, why the validator's steady state allocates nothing and keeps its scratch in a buffer
you own, and why `no_std` is reachable at all.

The same constraint shapes execution — draft §6 and §7. It is a Sans-I/O state machine: `poll_*`
and `handle_*` pairs, time passed in rather than read, and the
resolved values owned by the caller behind a trait rather than copied into a `Value` enum of ours, so
a handle from FFI or wasm is a first-class value and not a conversion step. A core shaped that way can
be driven by a `tokio` server, a `compio` one, a wasm module or an editor without any of them being
privileged — which is what lets the runtime adapters and the ergonomic macro layer be thin crates
*above* the core instead of assumptions baked *into* it.

The executor is here, behind the non-default `proto` feature: it covers query, serial mutation and
subscription execution, returns the response tree, and ships with the `smear::json` writer. Smear
still owns no transport, connection lifecycle or runtime adapter; those belong to the drivers above
the core. The table below is the specification coverage as it stands, and the [roadmap](#roadmap) is
the list of what is still missing, unchecked.

### What is implemented, and what is not

The specification is large, and smear covers the front half of it. Where a row below says a thing is
absent, it is absent — not partial.

| Draft section | State |
|---|---|
| §2 Language | Parsed in full, by two token streams and into two tree shapes. A document that is not GraphQL is refused with a diagnostic, lexer and parser alike and in both dialects: 24 codes in one `smear::syntax` family — `smear::syntax::unterminated-string`, `smear::syntax::unexpected-token`, `smear::syntax::resource-limit` — whichever layer refused, because draft §2 makes both "the document is not GraphQL" and a client cannot act on the difference |
| §3 Type System | Validated inside `Schema::build`: 77 distinct refusals, each with a schema in the test suite that makes it fire |
| §4 Introspection | The `__`-prefixed meta-schema is injected into every schema, so an introspection *query* is validated like any other document, and a schema can also be *built* from a server's introspection response. Behind `proto` the executor also **answers** `__schema` and `__type`, from the schema itself and without a resolver — graphql-js's full `getIntrospectionQuery` included — and what it answers builds back, through `Schema::from_introspection`, into the schema it describes. The meta-schema is the draft's: `@deprecated` takes a `String!` reason and stands on directive definitions too, `__Directive` answers `isDeprecated` and `deprecationReason`, `__Schema.directives` takes `includeDeprecated`, and every `includeDeprecated` is `Boolean! = false`. The answer is differential-tested against graphql-js 17.1.0's own `introspectionFromSchema` for the same SDL, directive deprecation included — the agreement fixture, GitHub's and GitLab's schemas, and a fixture of defaults — and every difference has to be one of eight recorded ones: (1) the order of `__schema.types`; (2) the built-in scalars nothing references, which smear lists and graphql-js leaves out — a subset of `Int`, `Float` and `ID`; (3) `defaultValue`'s print form, where both print the literal written, smear as `{a: 1}` and graphql-js 17 as `{ a: 1 }` with a block string kept, so two texts that differ are compared as the constant values they spell, numbers and enum values by spelling; (4) a directive's `locations`, in bit order in smear and in declared order in graphql-js; (5) `__schema.directives`, where smear appends the specified ones as `skip`, `include`, … and graphql-js as `include`, `skip`, …; (6) an interface's `possibleTypes`, compared as a set although, for a schema built from SDL, both sides answer it in document order; (7) `__DirectiveLocation`'s `FRAGMENT_VARIABLE_DEFINITION`, which graphql-js 17 lists and the draft's twenty values do not hold; and (8) `VARIABLE_DEFINITION`'s description, which smear keeps as graphql-js 16 worded it. Introspection can also be refused, by §5's opt-in `Rule::NoSchemaIntrospection` |
| §5 Validation | All 30 executable-document rules. Introspection can be switched off too, by an opt-in policy rule that is not a draft rule: `Rule::NoSchemaIntrospection`, which `RuleSet::ALL` leaves out |
| §6 Execution | **All three operations, behind the non-default `proto` feature.** `smear::proto`'s Sans-I/O executor does collect, coerce arguments, complete, resolve abstract types and propagate nulls. §6.2.2's serial mutation is structural rather than a contract — the top-level fields are withheld from `poll_resolve` rather than queued — and §6.2.3's subscription is a third value of the same at-most-one operation-kind phase, not a second type: `start` runs §6.2.3.1 and hands the driver the one source field to resolve into an event stream, each event it pushes back is one whole execution, and §6.2.3.2's one-result-per-event ordering is owned by the intake. What is still absent is the transport: the crate owns no stream, no clock and no timers, so the connection state machine and backpressure a long-lived operation needs live in a driver |
| §7 Response | **The tree, and the document written from it.** A finished execution hands back the response as a walkable tree, and its field errors carry §7.1.2's `path` and `locations`; `smear::diagnostic` carries the same response paths for a consumer that has no executor. All three of §7.1's result kinds are modelled — §7.1.1's execution result; §7.1.3's request error result as a distinct type with no `data` accessor at all, whose non-empty `errors` lists the executor's own §6.1 refusal or the driver's request errors — the syntax errors, validation failures and variable coercion failures raised where no executor exists, each a `RequestError` carrying its message, its §7.1.6 `locations` and its own `extensions`, built directly or from any `Diagnose`, under three ceilings of their own (`max_request_errors`, `max_request_error_message_bytes`, `max_request_error_locations`); and §7.1.2's response stream as the state of a running subscription rather than a container, because a crate that owns no stream cannot hold one. The response map's third entry is there too — the driver attaches a §7.1.7 *Extensions* map, a container that cannot hold a non-map, cannot grow past `max_extension_entries` or `max_extension_key_bytes`, and cannot be attached outside the one phase a response could carry it in; the executor hands the values back unread, at both of §7.1.7's sites. The per-*error* `extensions` of §7.1.6's error result format is carried in the same container, on a field error the driver reports through `handle_field_error_with` and on a driver's request error entry — which settles what [#126] had reserved here — while an error the executor raises carries none, field error and §6.1 refusal alike. `graphql-proto`'s `json` module, which `smear` re-exports as `smear::json` behind the same feature, writes both result kinds as §7.2.1 JSON, each error's `locations` and `extensions` included; serialising a driver's leaf stays the driver's, so the leaf is written by the value's own `WriteJson` or by a closure the driver passes |
| GraphQLx schemas | Parsed in full by both layers: suffixed numbers, `char`, constants, `const { … }` blocks, type aliases, a field's and a definition's default, and a union's members as types among the rest. Analyzed by `smear::analysis`, behind the non-default `analysis` feature: 59 codes of the analyzer's own family, `smear::graphqlx`, one of them reported only by the rule a backend composes and by a lowering to GraphQL, and three by a lowering alone, and 67 of GraphQL's, `smear::schema`, listed in `DiagnosticKind::ALL` and `graphqlx::schema::ALL`. Suffixed number literals, `char` (with `Options::char_from_string`), type aliases (`DefKind::Alias`, `TypeExprKind::Alias`, transparent expansion, `alias-cycle`, and `alias-misuse`), constants (`DefKind::Constant`, `Def::constant`, by-value matching with `Options::rounded_float_constants`, cycle and enum-collision checks), and constant expressions (`const { … }`, `b"…"`, `i"…"`, `Expr`, `Value::is_in_range`, `Options::integer_operands_in_floats`, `Options::integer_arithmetic`, and `Limits::max_expression_steps`) are lowered and analyzed in full. On every GraphQL document of smear's corpora, given as one `Flat` package, it gives the schema builder's verdict, but for three capacity ceilings of GraphQL's builder, which GraphQLx has only as `Limits` a consumer tightens to them; a differential test holds that code by code, lists each count it lets differ, and holds that under those limits the analyzer refuses each document the builder refuses for a ceiling. An output field's default is coerced against the field's type, an object literal of it may leave out a field that has a default (`Ty::has_default`), and one that leaves out another is `missing-default`. So may the default a scalar, an enum or an interface writes of its own (`Def::default`), and there an interface's value is an object type that implements it (`ValueKind::Variant`). A type written before a value (`Value::typed`) says what the value is, and converts nothing. A union's members are types of any kind, and its value is a value of one of them (`ValueKind::Variant`), said by the type written before it or chosen by what is written, `ambiguous-union-value` where more than one takes it. So is a union's own default, and with it every form of the language is analyzed |

Both counts are enumerable rather than asserted. `Rule::ALL` holds 33 entries — the 29 §5 rules that
need a runtime check, three non-specification resource budgets, and the opt-in policy rule that
`RuleSet::ALL` leaves out; §5.1.1 needs no entry because the grammar gives an executable document no
type-system branch to begin with. `SchemaErrorKind::ALL`
holds 77. Three floors in the test suite keep those numbers meaningful instead of decorative:
`liveness_floor` demands every rule have a document that fires it *and* a valid twin that does not,
`refusal_floor` demands the same of every schema refusal, and `branch_floor` adds 38 further rows
pinning sub-clauses that a single fixture per rule would leave unreached.

## What Smear Does That Other Rust GraphQL Parsers Do Not

Compared with `apollo-parser`, `graphql-parser`, `async-graphql-parser` and `cynic-parser`:

### One validator, reached two ways

Validation is not a separate tool bolted on after parsing. Draft §3 runs inside `Schema::build`, so a
malformed schema is refused once at startup rather than rediscovered on every request, and there is
exactly one implementation of it behind two entrances:

- **SDL** — `Schema::build`, over a parsed `TypeSystemDocument`.
- **An introspection response** — `Schema::from_introspection` renders a draft §4 response as SDL and
  hands it to the same builder.

The two do not carry identical guarantees, and the difference is worth knowing before you pick one.
An introspection response has no field for applied directives, so the directive-*usage* checks have
nothing to run on through that door — the type-structure rules run identically, the usage rules
cannot.

For executable documents, `validate_executable` runs the complete §5 rule set, and
`validate_executable_with` runs any subset of it that a `RuleSet` selects.

A document comes from either of the parser's two layers, `Syntactic` or `Lossless`, and the
validator reads it the same way whichever one answered. The syntactic layer stops at a text's first
syntax error; the lossless layer recovers, which is what lets an editor validate a schema or a query
somebody is still typing. The two kinds of error leave by two exits, and nothing merges them: syntax
errors by the sink the layer is handed, findings by the validator's sink or the builder's
`SchemaErrors`.

A document from the lossless layer holds the well-formed part of its text. `parsed.is_valid()` says
whether the text was a document, and `parsed.recovery()` how much of the text the document covers;
a caller that reads the validator's verdict alone is reading a partial verdict as a total one. The
validator's `Budget` prices validation and nothing before it, so a server that takes untrusted text
through the lossless layer bounds the parse with the layer's own limits, `LosslessLimits`.

### Two token streams, two tree shapes

Most Rust GraphQL parsers give you one. Smear's lexer has a `syntactic` stream that skips trivia —
whitespace, commas, comments — for servers and query execution, and a `lossless` stream that keeps
every byte of it, for formatters, linters and IDEs. The parser mirrors the split: an AST from the
first, and a rowan CST from the second, behind the `rowan_0_17` feature.

### Zero-copy, and a steady state that allocates nothing

Tokens and AST nodes hold slices into the original source; no token or node copies the text it spans.
The validator goes further: once its caller-owned `Scratch` and sink have seen a request the size of
the ones to come, validating performs **zero heap allocations**. That is measured rather than
asserted — `smear/tests/validator_allocation.rs` counts with a global allocator, and its
`the_gate_counts` test proves the counter moves, so a green reading means "nothing allocated" rather
than "nothing was looking".

### A source type you choose — on both halves of the parser

The syntactic doors are generic over the source type: `&str`, `&[u8]`, `bytes::Bytes`,
`bstr::BStr`, `hipstr::{HipStr, HipByt}`, packvec 0.1's `Vec<u8>` and `Utf8Vec` at any inline
budget, or your own. Pick a `Send + Sync + 'static` one and the AST becomes
`Send + Sync + 'static` with it, which is what makes parallel schema compilation and batched query
processing straightforward.

**The lossless parse doors reach the same set, through a sibling each** ([#121]). Every
`parse_*` door keeps its `&str` signature and its `-> Parse`, and beside it is a
`parse_*_from<Src: LosslessSource + ?Sized>(src: &Src) -> Result<Parse, Refused>`: a source is
borrowed as text or as bytes without a copy, a byte view is validated once, and one scanner runs
over the text either way. So `parse_document_from(&bytes)` works on `bytes::Bytes` directly,
without validating UTF-8 first, and answers byte-identically to `parse_document` over the same
bytes — same tree, same diagnostics, same verdict.

Two things differ between the pair and each says the same thing twice. The **parameter**, because a
generic one cannot be inferred where a `&str` could be coerced: `String` is both `AsRef<str>` and
`AsRef<[u8]>`, so a single generic door turns `parse_document(s.as_ref())` into an inference error
at every call site that ever wrote it. And the **return type**, because a rowan green tree stores
text as `&str` — so a `&str` source has already met the only requirement there is and cannot be
refused, while bytes can. A source that is not UTF-8 yields `Err(Refused::NonUtf8Source(refusal))`, whose
`refusal.valid_up_to()` and `refusal.source_len()` carry both numbers, and no `Parse` at all: no
empty tree to reprint, and nothing for a consumer that pairs a parse with a source to be handed.

**This is not yet true of the whole crate.** The lossless **projection** takes `&str`, and so the
lossless parser layer, which answers its document through the projection, reads `str` alone. The
introspection door takes `&str` too, and so does the one method of `proto`'s value trait that hands
a driver the name of a variable. The projection's reason is stated in the parser's own projection
headers — "Why `source` is a parameter, and why it stays `&str`" in
`smear-parser/src/graphqlx/lossless/project.rs`, and "Why `source` is a parameter, and why the pair
is checked" in its GraphQL twin — and it is about what a projection hands *back*: an AST borrowing
the caller's buffer, so the parameter is the AST's source type. The narrowings are not folklore
either way: `cargo run -p source-census -- --verbose` walks the public surface and prints every one
with a written reason, and counts them on its summary line — the narrowed parameters, those tracked
against issues [#121], [#103] and [#139] as things to widen rather than accepted shapes, and the
structural ones, among them the lossless parse doors above, recorded as narrow because they are,
beside the `_from` siblings that are not.

### A diagnostic contract, not a `Display` string

`smear::diagnostic` is what every error family in the crate answers: a stable machine `Code`, a
`Severity`, a primary source `Location` and any number of secondary `Label`s, plus `PathSegment` for
a §7.1.2 response path. So a consumer can render into `miette`, `ariadne`, `codespan-reporting`, an
LSP diagnostic or a GraphQL error response without re-deriving structure from a formatted sentence.
The families are `smear::syntax` (draft §2: every lexer and parser refusal, in both dialects),
`smear::schema` (§3), `smear::validation` (§5) and `smear::introspection`, and a code outlives every
rewording of the message beside it.
The contract is tokora's own `tokora::diagnostic::Diagnose`, re-exported unchanged, so a renderer
built for tokora's contract takes smear's errors as they are: [painty]'s `tokora` adapter draws
them as rustc-style snippets with no glue on either side. It is `core` plus a span type — no
allocation, no dependency smear does not already have, and not behind a feature.

### A kit for building GraphQL-like languages

The combinators, the generic AST nodes and the CST substrate are the reusable part, and GraphQLx is
the proof that they are: **114 syntax kinds against standard GraphQL's 88**, adding generics, `where`
clauses, type paths with package, dependency and parent-module roots, set and map literals, `use`
items with their globs and groups, and inline modules. It is a different language
built on the same substrate, not GraphQL with a few extras — and it is where you would start in
building your own.

GraphQLx tracks a moving dialect specification, so its surface is **semver-exempt** until that
stabilises, and so is `smear::analysis`, the analyzer of its schemas: a release may change any of
their paths, signatures or answers, and the CHANGELOG says each change. GraphQLx's schemas are
analyzed by `smear::analysis`, against smear's own rules and the rules GraphQLx shares with GraphQL;
the dialect has no executable-document validator and no executor.

## Quick Start

```toml
[dependencies]
smear = "0.0.1"
```

The validator is not a default feature yet — it flips into `default` alongside a minor bump, once its
API has settled. Until then:

```toml
[dependencies]
smear = { version = "0.0.1", features = ["validator"] }
```

### Parsing

```rust
# #[cfg(all(any(feature = "std", feature = "alloc"), feature = "parser", feature = "graphql"))] {
use smear::{
  lexer::tokora::{Parse as _, Parser},
  parser::graphql::{
    GraphQL,
    ast::ExecutableDocument,
    error::GraphqlErrors,
    syntactic::{GraphqlLexer, executable_document},
  },
};

let document = Parser::with_parser::<
  GraphqlLexer<'_, str>,
  ExecutableDocument<&str>,
  GraphqlErrors<&str>,
  _,
  GraphQL,
>(executable_document)
.parse_str("query Hero { hero { name } }")
.expect("the query parses");

assert_eq!(document.definitions().len(), 1);
# }
```

### Validating

Build the schema once, then validate each request against it. The `Scratch` and the `Budget` belong
to the caller and are reused across requests — that is what makes the steady state allocation-free.

```rust
# #[cfg(all(any(feature = "std", feature = "alloc"), feature = "validator"))] {
use smear::{
  lexer::tokora::{Parse as _, Parser},
  parser::graphql::{
    GraphQL,
    ast::{ExecutableDocument, TypeSystemDocument},
    error::GraphqlErrors,
    syntactic::{GraphqlLexer, executable_document, type_system_document},
  },
  validator::{Budget, First, Rule, Schema, Scratch, validate_executable},
};

let schema = Schema::build(
  &Parser::with_parser::<
    GraphqlLexer<'_, str>,
    TypeSystemDocument<&str>,
    GraphqlErrors<&str>,
    _,
    GraphQL,
  >(type_system_document)
  .parse_str("type Query { hero: Character } interface Character { name: String! }")
  .expect("the SDL parses"),
)
.expect("the SDL is a schema");

let mut scratch = Scratch::new();
let budget = Budget::default();

let request = Parser::with_parser::<
  GraphqlLexer<'_, str>,
  ExecutableDocument<&str>,
  GraphqlErrors<&str>,
  _,
  GraphQL,
>(executable_document)
.parse_str("{ hero { title } }")
.expect("the query parses");

let mut sink = First::new();
let invalid = validate_executable(&schema, &request, &mut scratch, &budget, &mut sink)
  .expect_err("`title` is not a field of `Character`");
assert_eq!(invalid.emitted(), 1);

let diagnostic = sink.get().expect("a diagnostic");
assert_eq!(diagnostic.rule(), Rule::FieldSelections);
assert_eq!(diagnostic.subject_source(), Some(&"title"));
# }
```

### Analyzing GraphQLx

The analyzer is behind the non-default `analysis` feature, which needs `std` or `alloc` beside it,
as the default has.

```rust
# #[cfg(all(any(feature = "std", feature = "alloc"), feature = "analysis"))] {
use smear::analysis::graphqlx::{
  Layout, Limits, Namespace, Options, Package, SourceFile, Tier, analyze,
};

// A library, and the root package that depends on it. smear reads no file: the caller supplies
// every package's texts.
let geo = Package::new("geo", Layout::Flat, Tier::Std)
  .with_files([SourceFile::new("geo.graphqlx", "type Point { x: Float! y: Float! }")]);
let app = Package::new("app", Layout::Flat, Tier::Std)
  .with_dependencies(["geo"])
  .with_files([SourceFile::new(
    "schema.graphqlx",
    "type Page<T> { items: [T!]! } type Query { points: Page<^::geo::Point> }",
  )]);
let analysis = analyze(&app, &[geo], &Limits::new(), &Options::new());
assert!(analysis.is_ok());

// Every written type is resolved and interned: `Page<^::geo::Point>` is one instantiation.
let model = analysis.model();
let page = model
  .lookup(Namespace::Type, "^::app::Page")
  .expect("the root package declares `Page`");
assert_eq!(model.instantiations(page).len(), 1);
# }
```

## Architecture

Six layers in four crates, and `smear` is an umbrella that re-exports all of them. The lower two
are generic over the source type and the dialect; the schema, validator and execution layers are
standard GraphQL only, and the analysis layer is GraphQLx only. `smear-compiler` holds three layers
as modules: the schema, which every build compiles, and the two compilers, each behind a feature of
its own, over one private kernel that the schema builder and the analyzer share.

| Layer | Crate | Reached as | What it is |
|---|---|---|---|
| Lexer | `smear-lexer` | `smear::lexer` | Source text to zero-copy tokens, in a syntactic or a lossless stream. The irreducible base — it has no feature of its own because everything above it is built on its token streams |
| Parser | `smear-parser` | `smear::parser` | Combinators that build an AST from the syntactic stream, and the rowan CST tower from the lossless one, plus the generic node definitions a new dialect reuses |
| Schema | `smear-compiler`, its `schema` module | `smear::validator::schema` | The built-once `Schema` and, behind the crate's `graphql` feature, draft §3 inside the builder. A consumer that only *reads* a schema takes the crate with `default-features = false` and a tier and gets no front end |
| Validator | `smear-compiler`, its `graphql` module | `smear::validator` | The draft §5 rules over a parsed request, the rule vocabulary and the diagnostic rendering, behind the crate's `graphql` feature |
| Execution | `graphql-proto` | `smear::proto` | Draft §6 as a Sans-I/O state machine: it says which field it needs next and waits to be told the answer, so the driver keeps the values, the resolvers and the runtime. Query, serial mutation and subscription execution are behind the non-default `proto` feature; it returns a response tree that `smear::json` writes as §7.2.1 JSON |
| Server | `graphql-http-proto` | `smear::http` | One Sans-I/O state machine per connection: GraphQL over HTTP, as event streams and over graphql-transport-ws, multipart uploads, and files with ranges and preconditions. The driver keeps the sockets, the clock and the resolvers. Behind the non-default `http` feature |
| Analysis | `smear-compiler`, its `graphqlx` module | `smear::analysis::graphqlx` | The GraphQLx schema analyzer: GraphQLx packages in, a resolved model and its diagnostics out. Its rules are visitors over the model, and a consumer's own rules walk it the same way. Behind the non-default `analysis` feature, which turns on the crate's `graphqlx` |
| Shared algorithms | `smear-compiler`, its private `kernel` module | not reachable | The interner, duplicate-name detection and cycle kernel that the schema builder and the analyzer both run on |
| Diagnostic | `tokora`, re-exported by `smear-compiler`'s `schema` | `smear::diagnostic` | The contract every error family above answers, so rendering is the consumer's choice. The trait is `tokora::diagnostic::Diagnose`: the lexer's and the parser's syntax errors implement it straight from `tokora`, and `smear-compiler` re-exports it as the ungated `smear::diagnostic` path it has always been |

**Depend on `smear` and enable features, or depend on a member directly** — the two are the same
code. `smear::lexer::X` and `smear_lexer::X` are one item, and so are `smear::validator::X` and
`smear_compiler::graphql::X`. A member is worth naming directly when you want exactly one layer: a
syntax highlighter wants `smear-lexer` and never resolves the parser tower; a driver that reads a
schema at execution time wants `smear-compiler` with `default-features = false` and a tier, and
never resolves the front end. Every feature a member declares is forwarded by `smear` under the
same name, with two exceptions: `smear-compiler`'s `graphql` and `graphqlx` are its two compilers,
and `smear`'s features of those names are the dialects, so `validator` is what turns on
`smear-compiler`'s `graphql`, and `analysis` its `graphqlx`. `ci/feature_reachability.py` checks
every pair by enumerating the members rather than by reading the umbrella's own table.

## Feature Flags

Eighteen features, and five aliases. The lexer is not one of them: it is the irreducible base, the
parser cannot exist without it, and a gate that can only ever be on is not a gate.

| Feature | Description | Default |
|---------|-------------|---------|
| `alloc` | The allocating API without the standard library: the dialect lexers and parsers, the validator, the executor and `json`. `std` gives the same API; with neither, `smear` is `no_std` and exports only what needs no allocator, as the tiers section below spells out. Implied by no feature | |
| `std` | Standard library support, and with it the allocating API; it does not turn `alloc` on. Off, the crate is `no_std` | ✓ |
| `graphql` | Standard GraphQL, in every layer | ✓ |
| `graphqlx` | Extended GraphQL, in the lexer and parser. Semver-exempt until the dialect stabilises | ✓ |
| `parser` | `smear::parser` — the combinators and the ASTs. Off, `smear-parser` is not in the graph at all and the umbrella is the lexer alone | ✓ |
| `validator` | `smear::validator` — the draft §5 rules, and the §3 pass inside `Schema::build`: `smear-compiler`'s `graphql` feature. Implies `parser` and `graphql`. Adds no third-party dependency | |
| `proto` | `smear::proto` — draft §6 query, serial mutation and subscription execution as a Sans-I/O state machine. It returns a response tree that `smear::json` writes as §7.2.1 JSON. Implies `validator`, because execution is entered with a document the §5 rules have already accepted. Adds `indexmap` for the §7.1.7 `extensions` maps — and, with `alloc`, `foldhash`, their hasher where `std` is off — and `itoa` and `zmij` for `smear::json`'s numbers. Defines no value type: the driver's own representation reaches it through a trait | |
| `http` | `smear::http` — the GraphQL server's machine, for GraphQL over HTTP, server-sent events and graphql-transport-ws, uploads and downloads. Implies `proto`, whose executor it runs, and `bytes_1`, out of which it reads requests; what serves needs `std` or `alloc`, which it does not imply. Adds `fulmar` for the protocols. It owns no socket and no runtime: a driver does | |
| `assert-contracts` | With `http`, the machine panics on a mistake of its driver's instead of reporting it, for the tests of a driver. Implies nothing | |
| `introspection` | `Schema::from_introspection`, building a schema from a draft §4 response: `smear-compiler`'s `introspection` feature. Implies `validator`; needs `std` or `alloc`, which it does not imply. Adds no third-party dependency | |
| `analysis` | `smear::analysis::graphqlx` — the GraphQLx schema analyzer: GraphQLx packages in, a resolved model and its diagnostics out, and rules as visitors over the model, smear's own and a consumer's: `smear-compiler`'s `graphqlx` feature. Implies `parser` and `graphqlx`; needs `std` or `alloc`, which it does not imply. Adds no third-party dependency | |
| `serde` | `Serialize` and `Deserialize` for `proto::Limits` and, with `http`, `http::Options`, so a deployment can read the executor's ceilings from its own configuration; a field the input leaves out takes its default. Takes effect with `proto`, which it does not imply, and implies no tier. Adds `serde` | |
| `materialized-numbers` | A second set of GraphQL value productions whose `Int` and `Float` leaves carry a number instead of a source slice. One tree, generic over the integer: `Int` is `i32` — the width draft §3.5.1 specifies — or `i64`, the reading that takes §2.9.1's unbounded grammar at its word and accepts literals the specification does not; a refusal names which. `Float` is `f64` at both, because draft §3.5.2 says `Float` **is** IEEE 754 double precision. **Numbers only** — strings keep their slice, because materialisation is required to allocate nothing the slice parser did not already allocate. Implies `parser` and `graphql`; adds no dependency, leaves the slice AST and the slice parser untouched, and keeps the slice parser available for the literals neither width can hold | |
| `rowan_0_17` | The lossless CST tower, over `rowan` 0.17. Implies `parser` and no tier; the tower needs `std` | |
| `bytes_1` | Support the `bytes::Bytes` source type, from `bytes` 1. Implies no tier | |
| `bstr_1` | Support the `bstr::BStr` source type, from `bstr` 1. Implies no tier | |
| `hipstr_0_8` | Support the `hipstr::{HipStr, HipByt}` source types, from `hipstr` 0.8. Implies no tier | |
| `packvec_0_1` | Support the packvec 0.1 `packvec::{Vec<u8, S>, Utf8Vec<S>}` source types, at any inline budget `S`. Implies no tier | |
| `lossless-coverage` | Per-node-kind hit counters for the lossless gates. Implies `rowan_0_17` | |
| `test-support` | The lossless suites' `test_support` scaffolding, and with `analysis` the analyzer's `test_support`, a hidden door to its model builder, and to analyses of the models it builds, for `smear`'s own tests. Not API | |

No feature but `default` switches a tier on: not a capability (`graphql`, `graphqlx`, `parser`,
`validator`, `proto`, `introspection`, `analysis`, …), and not a dependency feature, although
`bytes_1` and `hipstr_0_8` bring in a crate that links `alloc` on its own. So a
`default-features = false` consumer names `std` or `alloc` itself, and names `std` beside
`rowan_0_17`, because the lossless tower is written against the standard library.

A tier brings two crates of its own, and "adds no third-party dependency" above is measured against
them: on a target with pointer-width atomics, `smear-compiler`'s schema layer holds the text it
shares with `proto` in packvec 0.1, which brings `typenum` 1. With no tier, neither is compiled.

The five dependency features carry the major of the crate they enable, and the dependency is named
the same way, so a second major of one of them can be added beside it. The unversioned names —
`bytes`, `bstr`, `hipstr`, `packvec` and `rowan` — are aliases for the current version: each
enables its versioned feature and nothing else.

A lexer-only consumer — a syntax highlighter, a formatter front-end, token-level tooling — turns the
parser off, or names the member and skips the umbrella entirely. The two resolve the same code:

```toml
[dependencies]
smear = { version = "0.0.1", default-features = false, features = ["std", "graphql"] }
# or
smear-lexer = { version = "0.0.1", default-features = false, features = ["std", "graphql"] }
```

### The tiers: `std` and `alloc`

Every crate has the same two tier features, and they are independent: **`std`**, which is in
`default`, and **`alloc`**. The allocating API exists when either is on, so there are four builds
and every one is valid: neither, the **core** tier; `alloc` alone; `std` alone, the default; and
both. `std` does not turn `alloc` on, and no feature but `default` turns either on.

With neither, the crate is `no_std`, needs no allocator and compiles in every feature combination,
but it exports only what needs no allocation: `smear::lexer`'s `hints`, `keywords` (with
`keyword!`), `limits` and `punctuator`; `smear::parser`'s `combinator` (with `typed_keyword_atom!`);
and, through `smear::validator::schema`, the schema layer's `diagnostic` and `builtin`. The dialect
lexers and parsers, the schema representation and builder, the validator, the analyzer, the
executor and `smear::json` need `std` or `alloc`. A build that asks for them with neither compiles
and simply lacks them. The lossless CST tower needs `std` itself.

```toml
[dependencies]
smear = { version = "0.0.1", default-features = false, features = ["alloc", "graphql", "parser"] }
```

CI proves both builds without `std` on `thumbv7em-none-eabihf`, a target with no `std`. The `alloc`
tier is built there with every feature whose dependencies build without `std`, and `cargo tree`
asserts that nothing in that graph has its `std` feature on. The core tier is built as a
`staticlib` with every capability and no global allocator, which rustc refuses if anything in the
graph links `alloc`; a control that adds `alloc` to the same build must fail on exactly that.

Beyond those, CI cross-compiles `smear` with `--all-features` for fourteen targets including five
WebAssembly ones, and builds the validator's schema representation for `thumbv6m-none-eabi` — a core
with no compare-and-swap — through the `smear-noatomic` member, which `#[path]`-includes
`smear-compiler`'s own `schema/repr/` files so the proof cannot drift from the source.

Two limits on that claim, because they are the difference between "compiles" and "works". `smear`
itself does **not** build for `thumbv6m-none-eabi`: its AST offers an `Arc`-backed list spelling that
needs native atomics, which is why the no-atomic proof is about the schema representation rather than
the crate. And per [#124], the `not(std)` arm is compile-checked but **executed** by nothing: the one
row that runs the suite is `cargo test --all-features --no-fail-fast`, which has `std` on. Until
[#136] a test build could not even *compile* it — the crate's dev-dependency on itself omitted
`default-features = false`, so a `--no-default-features` selection resolved `std` back on, and every
narrowed row was really the default build wearing a narrower name. Treat `no_std` as a supported
build, not as a tested runtime.

## Benchmarks

All six live in `smear/benches`, as `smear`'s own `[[bench]]` targets, so `cargo bench` is the whole
suite. They are grouped by how many implementations are inside the timed region:

* `benches/solo/` — `lex_baseline` and `graphqlx`, where both sides are smear. The number is
  comparable only to an earlier run on the same machine.
* `benches/comparative/` — `executables` and `type_system` against four other Rust GraphQL parsers,
  and `benches/comparative/apollo/`'s `apollo_comparison` and `validator_comparison` against
  `apollo-parser` and `apollo-compiler`. The number is a ratio.

Every target sets `harness = false` and runs under criterion, so a run must name its target. The two
apollo ones additionally need the features they measure:

```sh
cargo bench -p smear --bench executables -- --quick
cargo bench -p smear --bench type_system -- --quick
cargo bench -p smear --features rowan_0_17,validator --bench apollo_comparison    -- --quick
cargo bench -p smear --features rowan_0_17,validator --bench validator_comparison -- --quick
```

Those two carry `required-features`, and an unmet `required-features` makes cargo *skip* a target in
silence. `cargo bench -p smear` therefore builds four of the six and exits 0; the CI step that closes
that names both targets explicitly.

**No tables here.** The ones this file used to carry were measured on an unrecorded commit, date and
machine, and had drifted far enough to understate the crate — so they were removed rather than
annotated, because a stale table with a caveat above it still reads as data. They go back when there
is a run worth publishing, and a run is worth publishing when it records the commit, the date, the
machine and the exact invocation, taken on a host verified idle before and after. Note that macOS
load average is not a usable signal for that — it reads around 3.3 at 80% idle.

## Who Should Use Smear?

- GraphQL tooling — IDEs, linters, formatters — which want the lossless tree and the recovering doors
- GraphQL servers, which want the syntactic tree, the built-once schema and the allocation-free
  steady state
- Schema analysis and validation tools
- Anyone building a GraphQL-like DSL, who wants the combinators and the CST substrate rather than a
  fixed grammar
- Compilers and code generators for GraphQLx schemas, which want the resolved model rather than the
  syntax

Smear is **not** a GraphQL server *yet*: it has a Sans-I/O execution core and JSON response writer,
but no transport, connection lifecycle or runtime adapter. A driver supplies those layers; the
[roadmap](#roadmap) is the rest.

Migration note: `smear-lexer` and `smear-parser` were merged into this crate in [#83] and are
separate crates again, joined by `smear-compiler` and `graphql-proto`. 0.0.1 released the schema
as a crate of its own beside the validator; both are now modules of `smear-compiler`, with the
GraphQLx analyzer beside them. **Nothing a consumer of `smear` writes changed**: `smear` re-exports
every layer under the module name it had, so `smear::lexer::X`, `smear::parser::X`,
`smear::validator::X`, `smear::proto::X` and `smear::diagnostic::X` all still resolve, and every
feature keeps its name and its meaning. A consumer that names a member directly finds the new paths
in the changelog. What the split adds is the option of depending on one layer directly — see
[Architecture](#architecture).

## Roadmap

Every box below is unchecked, and unchecked means absent — not partial, not planned-and-half-landed.
The first carries an inline exception, because execution's first phase has landed and a box that
stayed silent about it would be the reading this sentence exists to forbid. The list is what stands
between the current front end and a complete implementation.

- [ ] **§6 Execution** — the Sans-I/O engine described in the Overview. All three of §6.2's
  operations execute behind the non-default `proto` feature — query, serial mutation, and
  subscription as a phase of the same machine. What has not landed is everything a *transport*
  needs: the connection state machine, backpressure, and the timers a long-lived operation wants.
  That is why the box is unchecked.
- [ ] **Runtime adapters** — separate crates that drive the core from a `tokio` server, a `compio`
  one, or a wasm host. Thin is the point: each one is a driver, and the core stays runtime-free.
- [ ] **Macro layer** — deriving schema types and resolver wiring from Rust types, so the ergonomic
  surface sits *above* the core instead of being the only way in.
- [ ] **`graphql-transport-ws`** — the subscription transport. Execution now produces the stream
  §7.1.2 describes, one execution result per source event, so what is left is the wire protocol and
  the connection lifecycle around it.
- [ ] **Diagnostic rendering** — smear ships the contract and deliberately no renderer, so nothing
  here turns an error into a rendered snippet. The companion crate for that is [painty]: its
  `tokora` feature adapts `tokora::diagnostic::Diagnose`, the trait smear's syntax, schema,
  introspection, validation and GraphQLx analysis diagnostics answer, so it renders them as
  rustc-style snippets without either crate depending on the other.
- [ ] **A GraphQLx language server** — diagnostics, go-to-definition, completion and hover for
  schema authors, over the lossless CST and the analyzer.
- [ ] **GraphiQLx** — a schema explorer and validation playground, the analyzer in WebAssembly and
  its documentation view drawn from the model; query authoring after it.
- [ ] **A formatter** — over the lossless CST, keeping comments, descriptions and blank lines, and a
  printer from the model to SDL.

No dates. The order above is roughly the order in which each item unblocks the next.

## Contributing

Contributions are welcome! Please feel free to submit issues or pull requests.

## License

<sup>
Licensed under either of <a href="https://opensource.org/licenses/Apache-2.0">Apache License, Version
2.0</a> or <a href="https://opensource.org/licenses/MIT">MIT license</a> at your option.
</sup>

<br>

<sub>
Unless you explicitly state otherwise, any contribution intentionally submitted
for inclusion in this project by you, as defined in the Apache-2.0 license,
shall be dual licensed as above, without any additional terms or conditions.
</sub>

[Github-url]: https://github.com/al8n/smear/
[CI-url]: https://github.com/al8n/smear/actions/workflows/ci.yml
[codecov-url]: https://app.codecov.io/gh/al8n/smear
[doc-url]: https://docs.rs/smear
[crates-url]: https://crates.io/crates/smear
[#83]: https://github.com/al8n/smear/pull/83
[#103]: https://github.com/al8n/smear/issues/103
[#121]: https://github.com/al8n/smear/issues/121
[#124]: https://github.com/al8n/smear/issues/124
[#126]: https://github.com/al8n/smear/issues/126
[#136]: https://github.com/al8n/smear/issues/136
[#139]: https://github.com/al8n/smear/issues/139
[painty]: https://github.com/al8n/painty
