# smear-codegen-cli

The `smear-codegen` command. It writes the Rust that [`smear-codegen`](../smear-codegen) generates
from GraphQL and GraphQLx schemas, for a project that checks the file in and reads it in review, in
place of generating it from a `build.rs`. `publish = false` for now.

```sh
smear-codegen generate          # writes every output the manifest names
smear-codegen check             # exits 1 when one of them is not what would be written
```

It runs the base generator. A generator of a downstream's own, with its hooks and plugins, is Rust,
and calls the library from its own binary.

Give the schemas and the generated files `text eol=lf` in `.gitattributes`. A scalar's literal is
kept as the schema writes it, a block string's line ends with it, and the span table's bytes are of
the file as it was written.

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
| `[[output.extern-packages]]`: `package`, `path` | none | a package whose items another crate holds, at `path` |
| `span-table` | on | `<file>.spans.json` beside the file |
| `defined-at` | **off**, where the library has it on | each item's docs say where the schema defines it; in a file that is checked in, the line changes with every edit above the definition |
| `default-impls`, `schema-defaults`, `display` | off | the library's switches of those names |

A Rust fact of a scalar has no key: the schema's `@rust` states it.

### `[analysis]`

One table for the manifest: `extern-collections-as-written`, `judged-metadata`,
`char-from-string`, and one key for each limit, such as `max-value-steps`. A schema that meets a
limit is told to raise it, and this is where.

## Exit code

| Code | When |
|---|---|
| 0 | everything was written, or is up to date |
| 1 | a schema has an error, or `check` found a stale file |
| 2 | the manifest, the command line, or a file could not be read or written |

`generate` writes only the files that differ, and two texts that differ in their line endings alone
are equal. An output's directory must exist.
