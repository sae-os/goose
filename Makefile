.PHONY: build run test lint check clean

build: build/goose

build/goose: goose.mlb src/main.sml
	mkdir -p build
	mlton -output $@ goose.mlb

run: build
	@./build/goose

test: build
	@./build/goose > build/actual.txt
	cmp test/expected.txt build/actual.txt

lint:
	reuse lint

check: test lint

clean:
	rm -rf build
