# Inputs and diagnostics

Use `goose validate --policy FILE --observations FILE` to check syntax,
declarations and references. Use `goose check` with the same flags to also
enforce the policy. Both commands accept `--json`. Paths beginning with a
dash need a `./` prefix.

## Documents

Each UTF-8 file contains one list. Policies and legacy observations use `(format 1)`. Current observations use [format 2](collection.md#snapshot-compatibility).
Whitespace and semicolon line comments separate forms. Double-quoted strings
support escaped quotes and backslashes only. Nesting is limited to 128 lists.
Identifiers start with a lowercase ASCII letter followed by lowercase ASCII
letters, digits, periods, underscores or hyphens.

```scheme
(policy (format 1)
  (component "app")
  (component "library")
  (cycles error)
  (allow "app" "library" cargo))
```

Declare at least one component. Rules can reference later declarations.
Each rule grants a single direct, directional dependency of one kind.
Kinds are bare identifiers chosen by the producer, such as `cargo` or
`source-import`. All other crossings fail. No exceptions, wildcards or
inherited permissions exist. Unknown forms, duplicate declarations and
unknown components invalidate the input.

```scheme
(observations (format 1)
  (edge "app" "library" cargo "app/Cargo.toml" 10 3))
```

Each edge names the consumer, provider, kind, source file, line and column.
Coordinates are positive decimal integers. Paths are workspace-relative.
GOOSE collapses repeated slashes and dot segments and rejects parent segments,
absolute paths, backslashes, colons and control characters. No file lookup
occurs. Empty observation sets are valid. Counts include repeated records.
Identical forbidden findings at the same normalized site appear once.
Different sites remain separate. Same-owner imports are internal.

The cycle setting is optional and defaults to `error`. Choose `warning` for
nonfatal cycle reports or `off` to omit them. All crossings participate in
cycle analysis, including forbidden ones. Each strongly connected group of
two or more components yields one deterministic closed path. Direct
violations always fail regardless of this setting.

## Results

Human diagnostics use stderr. Successful summaries use stdout. Invalid
documents point to the input file with one-based lines and byte columns.
Forbidden dependencies point to supplied source locations.

| Exit | Meaning |
| --- | --- |
| 0 | Success, possibly with warnings |
| 1 | Forbidden crossing or fatal cycle |
| 2 | Invalid arguments or input |
| 4 | Input file I/O failure |

JSON mode writes one object to stdout, including on failure.

```json
{"version":1,"exit":0,"diagnostics":[]}
```

Each diagnostic has `severity` (error or warning), `code`, `message` and
`location` (null or an object with `file`, `line` and `column`). Use the code
for classification. E001 covers syntax, E002 arguments, E100 declarations,
E201 forbidden crossings, E202 and W202 cycles, and E300 file access.

E162 identifies an unclassified computed read. See
[coverage and read classification](collection.md#checking-coverage)
for the live coverage report and resolution options.
