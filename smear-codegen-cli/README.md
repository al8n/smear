# smear-codegen-cli

The `smear-codegen` command. It writes the Rust and lowered GraphQL SDL files that
[`smear-codegen`](../smear-codegen) produces from GraphQL and GraphQLx schemas, for a project that
checks the files in and reads them in review, in place of generating them from a `build.rs`.
`publish = false` for now.

```sh
smear-codegen generate          # writes every output the manifest names
smear-codegen check             # exits 1 when one of them is not what would be written
```

It runs the base generator. A generator of a downstream's own, with its hooks and plugins, is Rust,
and calls the library from its own binary.

Give the schemas and the generated files `text eol=lf` in `.gitattributes`. A scalar's literal is
kept as the schema writes it, a block string's line ends with it, and the span table's bytes are of
the file as it was written.

## An error in generated code

rustc's messages point into the generated file. `explain` reads cargo's JSON messages and adds, to
each message about a generated file that has its `<file>.spans.json` beside it, the line of the
schema it comes from:

```sh
cargo check --message-format=json | smear-codegen explain
```

```text
error[E0277]: `Instant` doesn't implement `Debug`
  --> /…/out/schema.rs:812:5
  = schema: schema.graphqlx:41:3, the field `started` of `Session`
```

Every other message is printed as rustc wrote it, on stderr; a line that is no JSON object goes to
stdout. `--messages <path>` reads a file in place of stdin, and `--root <path>`, by default the
working directory, is where a relative file name is looked for. The exit code is 1 when the build
failed or a message is an error's, 2 when the messages could not be read, and 0 otherwise. A table
that is not of the file beside it is not believed.

## The manifest

`smear-codegen.toml` in the working directory, or the file `--manifest` names. Every path in it is
relative to its own directory. A key it does not know is a mistake.

```toml
[[package]]
name = "app"
dir = "schema"
layout = "directory"            # or "flat"
tier = "std"                    # or "alloc", "core"
dependencies = ["geo"]

[[package]]
name = "geo"
dir = "../geo/schema"
layout = "flat"
tier = "alloc"

[[output]]
file = "src/schema.rs"
root = "app"                    # the package that is the program
waive = ["smear::schema::missing-query-root-operation-type"]
span-table = false

[[graphql]]
file = "schema.graphql"
root = "app"
```

### `[[package]]`

| Key | | |
|---|---|---|
| `name`, `dir`, `layout`, `tier` | required | the package's name, its schema files, and the tier its runtime stands on |
| `dependencies` | optional | names of other packages of the manifest |

### `[[output]]`

| Key | Default | Sets |
|---|---|---|
| `file`, `root` | required | the Rust file, and the package that is the program |
| `waive` | none | codes of smear's that do not stop the run |
| `base-form` | `"package"` | `"file"` for GraphQL |
| `[output.base-names]`: `package`, `file`, `rust`, `default-directive`, `default-literal` | the library's | the names of the base's package, file and definitions |
| `scope`, `vitrina`, `tier` | the library's | the scope marker's name, the path to vitrina, the tree's tier |
| `[output.derives]`: `structs`, `unit-enums`, `value-enums` | the library's | lists of derive paths |
| `[output.interfaces]`: `ext-trait`, `value-enum`, `ext-suffix`, `value-suffix` | the library's | what an interface is written as |
| `[output.arguments]`: `suffix` | off | the table, empty or not, writes a struct for the arguments of each field; the key says what its name ends with, `Args` unless set |
| `[[output.extern-packages]]`: `package`, `path` | none | a package whose items another crate holds, at `path` |
| `span-table` | on | `<file>.spans.json` beside the file |
| `defined-at` | **off**, where the library has it on | each item's docs say where the schema defines it; in a file that is checked in, the line changes with every edit above the definition |
| `default-impls`, `schema-defaults`, `display` | off | the library's switches of those names |
| `default-directive-read` | on | whether `@default` states a field's default |
| `[output.serde]`: `serialize`, `deserialize`, `path` | off | the table, empty or not, turns serde's two derives on; a key turns one off, or says where serde is |

A Rust fact of a scalar has no key: the schema's `@rust` states it.

### `[[graphql]]`

| Key | Default | Sets |
|---|---|---|
| `file`, `root` | required | the lowered GraphQL SDL file, and the package that is the program |
| `base-form` | `"package"` | `"file"` for GraphQL |
| `[graphql.base-names]`: `package`, `file`, `rust`, `default-directive`, `default-literal` | the library's | the names of the base's package, file and definitions |
| `max-rows` | the library's | `Lowering::with_max_rows` |
| `max-text-bytes` | the library's | `Lowering::with_max_text_bytes` |
| `max-nesting-depth` | the library's | `Lowering::with_max_nesting_depth`, at most what the parser takes, 24 |

Every `[[graphql]]` entry is validated through GraphQL's schema builder before anything is written;
a schema without a query root or with any validation error fails without writing the file. Base
directives (`@rust`, `@default`) are not written to the lowered SDL.

### `[analysis]`

One table for the manifest: `extern-collections-as-written`, `judged-metadata`,
`char-from-string`, `rounded-float-constants`, `integer-operands-in-floats`,
`integer-arithmetic` (`"final-value"`, `"every-step"` or `"rust"`), and one key for each limit, such
as `max-value-steps`. A schema that meets a limit is told to raise it, and this is where.

## Exit code

| Code | When |
|---|---|
| 0 | everything was written, or is up to date |
| 1 | a schema has an error, or `check` found a stale file |
| 2 | the manifest, the command line, or a file could not be read or written |

`generate` writes only the files that differ, and two texts that differ in their line endings alone
are equal. An output's directory must exist.
