.PHONY: build run test lint check clean

build: build/goose

build/goose: goose.mlb $(wildcard src/*)
	mkdir -p build
	mlton -output $@ goose.mlb

run: build
	@./build/goose $(ARGS)

build/unit: $(wildcard src/* test/*.sml test/*.mlb)
	mkdir -p build
	mlton -output $@ test/unit.mlb

test: build build/unit
	@./build/unit
	@sh test/git.sh
	@sh test/cli.sh
	@sh test/stress.sh 1729 3

lint:
	reuse lint

check: test lint

clean:
	rm -rf build

.PHONY: bench
bench: build build/generate
	@sh bench/run.sh

build/generate: bench/generate.sml
	mkdir -p build
	mlton -output $@ $<

.PHONY: bench-analysis
bench-analysis: build build/analysis
	@sh bench/analysis.sh

build/analysis: bench/analysis.sml
	mkdir -p build
	mlton -output $@ $<

.PHONY: bench-collectors
bench-collectors: build build/mixed
	@sh bench/mixed.sh

build/mixed: bench/mixed.sml
	mkdir -p build
	mlton -output $@ $<

.PHONY: bench-compare
bench-compare: build build/mixed
	@test -x "$(BASELINE)" || { echo 'Set BASELINE to a previous goose executable'; exit 2; }
	@BASELINE="$(BASELINE)" sh bench/compare.sh

.PHONY: stress
SEED ?= 1729
ITERATIONS ?= 1000
export SEED ITERATIONS
stress: build
	@sh test/stress.sh "$$SEED" "$$ITERATIONS"
