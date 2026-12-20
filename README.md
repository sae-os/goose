# GOOSE

Graph-Oriented Ownership and Structure Evaluator checks observed dependencies
against a project's architecture policy. It can scan source files and build scripts or
check saved observations offline. A passing check covers the supported
references in the selected snapshot. It cannot establish the complete build graph.

```sh
nix run . -- collect --root examples/source --owners examples/owners.sexp
nix run . -- coverage --root examples/source --owners examples/owners.sexp --json
nix run . -- check --root examples/source --owners examples/owners.sexp --policy examples/live.sexp
```

**Git checkouts use staged bytes.** Stage the edits you want analyzed.
Outside Git, GOOSE reads files directly. See [collection](docs/collection.md)
for ownership, coverage and generated files.

To validate or replay saved observations:

```sh
nix run . -- validate --policy examples/policy.sexp --observations examples/observations.sexp
nix run . -- check --policy examples/policy.sexp --observations examples/observations.sexp --json
```

Try `examples/forbidden.sexp` instead to see two denied source imports.
These examples illustrate SaeOS ownership using sample locations.
See the [input and output contracts](docs/format.md).

## Architecture analysis

Run `nix run . -- stats --policy examples/policy.sexp --observations examples/observations.sexp`.
See [architecture queries](docs/analysis.md) for graph exports, dependency paths,
impact, metrics and regression checks with `goose diff`.

## Development

```sh
nix develop
make
make run ARGS="check --policy examples/policy.sexp --observations examples/observations.sexp"
make check
```

The shell supplies MLton, GNU Make, diffutils, Git, GNU time and REUSE. `make build`
produces `build/goose`. `make test` runs unit and CLI tests. `make lint`
checks licensing. `make check` runs both. `make clean` removes build outputs.
For machine consumers, invoke `build/goose` directly to preserve exit codes.

CI runs `nix develop -c make check`, `nix flake check` and `nix build --no-link`.
Licensed under [AGPL-3.0-only](LICENSE).
