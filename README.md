# GOOSE

Graph-Oriented Ownership and Structure Evaluator is a planned architecture
checker written in Standard ML. This initial executable prints `Hello, World!`.
Dependency analysis is still to come.

Run it directly with `nix run .` or enter the development shell with
`nix develop`. The shell provides MLton, GNU Make, diffutils and REUSE.

| Command | Purpose |
| --- | --- |
| `make` or `make build` | Compile the executable into `build/goose` |
| `make run` | Build and run GOOSE |
| `make test` | Compare stdout byte for byte with the expected greeting |
| `make lint` | Check REUSE licensing |
| `make check` | Run tests and licensing checks |
| `make clean` | Remove local build output |

CI runs `nix develop -c make check`, `nix flake check` and
`nix build --no-link` on pushes and pull requests.

Licensed under [AGPL-3.0-only](LICENSE).
