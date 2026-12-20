# Collecting dependencies

`goose collect --root DIR --owners FILE` sends a format 2 observation
document to stdout. Pass `--policy FILE` instead or alongside the map to
use inline declarations and verify component names. Collection does not
evaluate permissions. Redirect stdout to a **new** file outside the tree.
A shell truncates an existing destination even if collection fails.

`goose check --root DIR --policy FILE [--owners FILE] [--json]` collects
and evaluates in memory. It returns the same findings as checking the
export against the same policy. Use `--observations` instead of `--root`
to replay. Use --json for checks and analysis. Collection writes S-expressions.

## Snapshot

The root is the scan scope. In a Git checkout GOOSE reads index paths and
their blob IDs using Git, even for a subdirectory. It includes staged
additions and partial edits, ignores subsequent working-tree changes and
omits staged deletions. A referenced untracked file is missing. Unmerged
entries and intent-to-add placeholders fail. Git must support the flags
layout of `ls-files --stage --debug -z`. Git failures never trigger a
filesystem fallback. Git is provided by the Nix package. No staging, fetch,
build or macro execution is required.

Outside Git, choose a directory containing only inputs. GOOSE traverses
the whole tree, including hidden files and build directories. Remove build
artifacts from the scan scope. Symlinks in the inventory, Git submodules
and special filesystem entries are unsupported. Use a stable tree while
scanning. Explicit CLI document paths are always read as supplied, including
policies and maps stored outside the checkout.

## Mapping files to components

```scheme
(owners (format 1)
  (own "." "distribution")
  (own "sources/kernel" "kernel")
  (own "sources/kernel/test.rs" "tests")
  (repository "sources/kernel")
  (generated "sources/kernel" "vdso.so" "kernel"))
```

The three declaration forms above also work directly inside a policy
after its format declaration. Inline and standalone mappings merge.
Identical entries coalesce. Conflicting owners for the same normalized
path or output are errors. Most specific whole-path prefixes win.
Every scanned source and referenced target needs an owner. With only an
owners file the IDs define the names. A supplied policy must declare them.

Use `repository` for independent Git checkouts beneath the root, including
ignored directories. Each has its own index snapshot. Missing roots and
overlapping file claims fail. Root-relative paths are portable slash paths.
GOOSE reduces relative reference steps before lookup and rejects escapes.

## What gets collected

- `cargo` covers local path dependencies in Cargo.toml, including aliases,
  optional, target-specific, build and dev dependencies. An inherited path
  is relative to the nearest ancestor workspace declaration. Evidence points
  at the consumer. External registry and remote packages have no local edge.
  The native reader supports ordinary single-line quoted values, dotted
  keys, dependency subtables, inline tables and feature arrays. It is not
  a TOML validator or a Cargo resolver. Patches, replacements, explicit
  package workspace redirection and multiline TOML strings are unsupported.
- `source-import` covers literal Rust path attributes and include! calls.
  `data-import` covers include_str! and include_bytes!. The scanner reads
  all .rs files, including tests and disabled features. It skips comments
  and strings, accepts raw strings and resolves relative to the referring
  file. It does not resolve implicit modules, expand macros or evaluate cfg.
  Macro templates can therefore contribute references. Use parenthesized
  inclusion macros. Escaped paths, conditional path attributes and path
  attributes inside inline modules are unsupported.
- `generated-input` recognizes `include_bytes!(concat!(env!("OUT_DIR"), "/vdso.so"))`
  and equivalent include forms. Declare the nearest package directory, exact
  relative output and owner. This asserts ownership without checking the build
  script or reading its products. A declaration grants no permission.

Malformed or unresolved references detected by these collectors return 2.
I/O failures return 4. No partial observation document is emitted. A complete
check returns 1 for policy violations. See [diagnostics](format.md).

## Local measurements

Run `make bench` inside `nix develop`. It generates temporary filesystem
fixtures of 100 through 100,000 Rust files, verifies one data edge per file
and reports wall seconds and peak KiB from GNU time. It excludes generation
from measured time. No CI thresholds or external repositories are involved.

## Selecting collectors

All live commands select all nine collectors by default. For a narrower
baseline, pass a comma-separated list. Live options also apply to the
right side of a saved-versus-live diff.

```sh
goose collect --root examples/source --owners examples/owners.sexp --collectors cargo,rust
goose check --root examples/source --policy examples/live.sexp --owners examples/owners.sexp --config examples/resolution.sexp --profile bios
```

| Collector | Recognized forms |
| --- | --- |
| cargo, rust | Package and source references described above |
| make | Includes, file-like prerequisites, script paths, simple conditionals, assignments, bounded calls, addprefix, addsuffix, strip, abspath and subst |
| c | C and C++ includes, including preprocessed assembly |
| nix | Relative paths, imports, builtins.readFile, simple bindings, interpolation and path addition |
| linker | INCLUDE, GROUP, INPUT, Cargo config link-arg=-T and build.rs rerun-if-changed |
| asm | .include, %include, include, .incbin and incbin |
| shell | Dot and source, local scripts, simple assignments, dirname of $0, cat, head, tail and wc |
| python | Import and from, relative imports, simple importlib and runpy calls, with_name, literal file reads and subprocess script paths |

These scanners never run the scanned build or consult installed libraries.
They recognize a static subset. Make fragments have file-local variables.
Pass shared variables explicitly. Unknown conditions retain references in
both arms. A selected profile can narrow simple Make and C conditions.
Assignments across branches, multiline expressions, shell pipelines,
computed imports and arbitrary macros may still be missed or overcounted.
For recognized unresolved references, supply a declaration or correct the
source. Inspect the evidence before using results to move code.

## Resolution

Use [the example](../examples/resolution.sexp) with --config. Each rule
has a root-relative file or directory scope, a key and a value. Use "."
for the whole tree. Keys and values are quoted strings.

- bind supplies a variable value. More specific scopes win. A named profile
  appends its rules when selected with --profile.
- search adds ordered roots for c, python, linker or asm.
- map redirects an unresolved collector:key to one indexed file.
- generated assigns an artifact to a component. Its edge is checked normally.
- external identifies an external provider without creating a local edge.
  A final .* or /* matches a namespace. Declare the parent separately.
- input enumerates additional concrete files for linker build declarations
  or Python Path reads over a computed set. Repeat the rule per file.

For example, (map "scripts" "shell:$tool" "tools/setup.sh") supplies a
concrete input. Local candidates take priority. Conflicting fallback
providers fail. Directory evidence records the directory without adding
dependencies on every descendant.

### Compilation databases

Pass --compile-commands FILE with the c collector. Provide a JSON array
of entries with directory, file and arguments or command. Relative
directories start at the scan root. Absolute paths must fall inside it.
Use arguments for complex quoting. The restricted command reader rejects
shell expressions. Search quoted siblings first, then -iquote for quoted
includes, -I, configured roots and -isystem. Distinct search contexts flow
through nested includes. Duplicate contexts collapse. Multiple contexts
resolving the same include to the same file retain separate evidence and
one policy site. Compiler defaults and preprocessing flags are not inferred.

## Snapshot compatibility

Format 2 carries provenance, length-prefixed evidence strings and the
existing edge forms. Provenance records inventory mode, versioned collector
selection, profile and stable comparison keys for ownership, resolution
and compilation search contexts. These keys are for comparisons only.
The evidence fields record site, kind, context and destination category
followed by target details. External and directory entries have no edge.
Replay uses the edges. Keep the original configuration to repeat collection.

Format 1 has unknown coverage. An informational diff warns on unknown or
different coverage. Enforcement returns 2 unless explicitly overridden
with --dangerously-enforce-across-different-coverage. A policy mismatch
requires its own override. Both overrides require --fail-on-regression.
Review the coverage change before interpreting new findings.

Run `make bench-collectors` for an eight-language synthetic tree at the
same four sizes as `make bench`. Each source has one expected data edge.

## Checking coverage

Use the same live inputs as collect. Supply an owners file, a policy with
inline ownership, or both.

```sh
goose coverage --root examples/source --owners examples/owners.sexp
goose coverage --root examples/source --owners examples/owners.sexp --json
```

JSON version 1 reports the inventory mode, unique source count, file counts
per collector, resolved edge count and evidence for generated files,
external providers, runtime reads and directories. A .S file counts once
in uniqueFiles and contributes to both C and assembly. Coverage does not
evaluate permissions. Run check for that. Saved snapshots omit file counts,
so coverage requires a live root.

A complete scan means the selected static readers finished. It cannot
guarantee every construct was recognized. On failure the report marks
complete as false and shows the first blocker under unresolved, unsupported
or errors. Input and resolution failures exit 2. I/O failures exit 4.
No partial snapshot is published for a resolution failure.

### Classifying computed reads

Recognized Python open, read_text and read_bytes calls and Shell read
commands with unresolved variable paths require a classification. E162
provides a key based on the statement and call offset. Copy the key from
your diagnostic. Whitespace or expression changes can require review.
For example, a test reading a temporary log might use this declaration.

```scheme
(resolution (format 1)
  (runtime "scripts/account-test.py" "python:read-930F5CD2283002F8" "test process output"))
```

Use runtime only for execution-time files. It matches the exact source
file and key. A literal local dependency still produces a policy edge.
For a finite set of source files use a separate input rule per path with
the same read key. Use generated for an artifact, external for a provider
or map for one source. Conflicting classifications fail. Review older
Shell variable mappings before adding a new declaration.

### Conditional and comparison rules

Make preserves sets of assignments through unknown branches, including
an omitted else and chained else ifeq. The limit is 256 distinct states
at a join. Supply profile bindings if the scan exceeds that limit.
Each expansion is limited to 65,536 bytes and 24 levels of recursion.

The compilation key includes the normalized file for each explicit
context. Order within each search path matters. Repeated identical
entries and changes in record order leave the key unchanged. Changed
collector versions can make older snapshots incompatible for enforcement.
Regenerate both snapshots with the same executable and settings.

## Reproducing reliability and performance tests

```sh
make check
make stress SEED=1729 ITERATIONS=1000
make bench-compare BASELINE=/absolute/path/to/previous/goose
```

The stress target runs offline and prints the seed. Failures retain a
temporary fixture and print the replay command. CI runs three cases
alongside the unit tests and deterministic Git fault injection.

The comparison target generates four sizes from 100 to 100,000 sources.
Each tree contains three Cargo manifests and files for the other eight
collectors. Expect two fewer edges than sources. Both binaries process
the same tree before and after staging. GNU time measures collection,
validation and stats separately. Stats includes snapshot parsing.
Generation and staging are outside the timed commands. The script compares
edge lines and replay results. Repeated files benefit from the bounded
per-scan Git blob cache. Results on unique source trees may differ.
