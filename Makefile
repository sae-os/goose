.PHONY: build run test lint check clean

build: build/goose

build/goose: goose.mlb $(wildcard src/*)
	mkdir -p build
	mlton -output $@ goose.mlb

run: build
	@./build/goose

build/unit: $(wildcard src/* test/*.sml test/*.mlb)
	mkdir -p build
	mlton -output $@ test/unit.mlb

test: build build/unit
	@./build/unit
	@./build/goose > build/actual.txt
	cmp test/expected.txt build/actual.txt

lint:
	reuse lint

check: test lint

clean:
	rm -rf build
