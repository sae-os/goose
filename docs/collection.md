# Collecting dependencies

`goose collect --root DIR --owners FILE` sends a format 1 observation
document to stdout. Pass `--policy FILE` instead or alongside the map to
use inline declarations and verify component names. Collection does not
evaluate permissions. Redirect stdout to a **new** file outside the tree.
A shell truncates an existing destination even if collection fails.

`goose check --root DIR --policy FILE [--owners FILE] [--json]` collects
and evaluates in memory. It returns the same findings as checking the
export against the same policy. Use `--observations` instead of `--root`
to replay. JSON is available for checking and validation only.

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
