# GOOSE

Graph-Oriented Ownership and Structure Evaluator checks observed dependencies
against a project's architecture policy. It runs offline and reads two explicit
files. It does not scan a checkout. A passing check covers only the observations
you supply.

```sh
nix run . -- validate --policy examples/policy.sexp --observations examples/observations.sexp
nix run . -- check --policy examples/policy.sexp --observations examples/observations.sexp --json
```

Try `examples/forbidden.sexp` instead to see two denied source imports.
These examples illustrate SaeOS ownership using sample locations.
See the [input and output contracts](docs/format.md).

## Development

```sh
nix develop
make
make run ARGS="check --policy examples/policy.sexp --observations examples/observations.sexp"
make check
```

The shell supplies MLton, GNU Make, diffutils and REUSE. `make build`
produces `build/goose`. `make test` runs unit and CLI tests. `make lint`
checks licensing. `make check` runs both. `make clean` removes build outputs.
For machine consumers, invoke `build/goose` directly to preserve exit codes.

CI runs `nix develop -c make check`, `nix flake check` and `nix build --no-link`.
Licensed under [AGPL-3.0-only](LICENSE).
