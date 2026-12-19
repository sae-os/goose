# Architecture queries

Every query requires a policy. It provides the component list (including
isolates), permissions and severities. Supply a saved observation file or
a live root with the same [snapshot rules](collection.md) as check.

```sh
set -- --policy examples/policy.sexp --observations examples/observations.sexp
goose graph "$@" --format dot
goose inspect kernel "$@"
goose impact elf "$@" --json
goose explain kernel elf "$@" --alternatives --limit 10
goose stats "$@"
goose graph --root examples/source --owners examples/owners.sexp --policy examples/live.sexp
```

Arrows point from consumer to provider. All observed crossings participate,
including forbidden ones. Self references count as internal observations and
never form inter-component cycles. Queries report findings without failing
on violations. Use `check` to enforce the current policy.

- `graph` supports `--format text` (default), `dot`, `mermaid` and `json`.
  DOT and Mermaid contain source text for external renderers. Nodes in
  the same cycle share a label keyed by the first component in the group.
- `inspect ID` lists direct dependencies and dependents with typed evidence,
  permissions, site counts, metrics and full cyclic group membership.
- `impact ID` traverses incoming edges and reports each possible dependent
  once at its minimum distance. It excludes the starting node. Reachability
  is a reason to consider a test, not proof that it must fail.
- `explain FROM TO` shows one shortest path, breaking ties by component ID.
  It reports permissions for each hop and kind independently. No path
  produces `reachable=false`. Unknown IDs are errors. An ID reaches itself
  in zero steps. `--alternatives` lists up to 100 simple paths, shortest
  first. Set a positive `--limit N` or explicitly pass `--unlimited`.
  The latter can take exponential time and memory. `truncated` signals
  whether additional paths were found beyond the selected cap.
- `stats` includes raw observations, distinct typed source sites, internal
  and external observation counts, distinct directed pairs and typed
  relationships, forbidden site counts, isolates, cyclic groups and metrics.

## Metrics

Fan-in counts distinct direct consumers and fan-out counts distinct direct
providers. Transitive counts include direct neighbors and exclude self.
Depth counts edges along the longest outgoing path after each strongly
connected group becomes one node. Leaf groups have depth zero. Instability
is fan-out divided by total fan-in plus fan-out. Isolates have undefined
instability (JSON null). Comparisons use exact fractions.

Optional policy declarations control the severity of per-component increases
in `diff`. Omitted severities default to error. Each metric can appear once.

```scheme
(policy (format 1)
  (component "app")
  (component "lib")
  (allow "app" "lib" cargo)
  (metric fan-in warning)
  (metric fan-out error)
  (metric depth error)
  (metric instability warning)
  (metric transitive-dependencies error)
  (metric transitive-dependents info))
```

Removing a consumer can raise instability. Choose severity accordingly.
Undefined transitions are informational. No metric can waive a forbidden edge.

## Comparing architectures

```sh
goose diff examples/observations.sexp examples/forbidden.sexp --policy examples/policy.sexp
goose diff saved.sexp --root . --owners owners.sexp --policy policy.sexp --fail-on-regression
goose diff old.sexp new.sexp --before-policy old.policy --after-policy new.policy --json
```

Use two saved inputs or a saved baseline and live collection. Diff separates
policy settings, components, typed relationships, evidence, forbidden sites,
cycle groups and metrics. It compares distinct site counts per consumer,
provider, kind and source file. Line moves alone are ignored unless
`--exact-locations` is set. File moves may produce removals and additions.
A snapshot cannot establish target symbol identity, rename history or which
policy and external ownership map originally produced it.

Diff is informational by default. `--fail-on-regression` returns 1 for
increased forbidden evidence, new error-level cyclic pairs (including
merged groups), cycle promotion to error or any error-level metric increase.
Reductions elsewhere never cancel a regression. Existing unchanged errors
alone do not fail the comparison.

Enforcement requires equivalent decoded policies. Order, comments and
explicit defaults do not matter. Permissions, components, severities and
normalized inline mappings do. Different policies return 2 unless both
policy flags and `--dangerously-enforce-across-different-policies` accompany
`--fail-on-regression`. This explicitly accepts that tighter rules alone
can fail the comparison. The after-policy controls metric severity. Inspect
policy changes separately before attributing an improvement to source changes.
The override warns on stderr and is recorded in JSON.

## Output and verification

`--json` emits a single object with `version` 1, `command`, `exit` and
command-specific fields. Graph returns components, cycles and relationships.
Inspect returns dependencies and dependents, impact returns distances,
explain returns routes with hop evidence, and stats returns per-component
metrics. Diff includes both totals, changes with severity and cause, regression,
policiesDiffer, override and warnings. Errors use the existing
[diagnostic envelope](format.md). Invalid input returns 2 and I/O failures
return 4. On a failed output stream, discard any partial output.

Run `make bench-analysis` inside the development shell to time stats,
impact and identical-input diffs on synthetic binary dependency trees.
Measurements include parsing and JSON export. Timings depend on graph shape.

Compare [collection provenance](collection.md#snapshot-compatibility)
before enforcing regressions. JSON diffs include coverageCompatible and
coverageOverride separately from policy compatibility.
