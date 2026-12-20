set -eu
seed=$1
iterations=$2
for arg in "$seed" "$iterations"; do
    case "$arg" in ''|0*|*[!0-9]*) exit 2;; esac
    test "$arg" -le 2147483647 || exit 2
done
dir=$(mktemp -d)
trap 'echo "Failure retained at $dir, replay with make stress SEED=$seed ITERATIONS=$i" >&2' EXIT
src=$dir/tree
i=0
mkdir -p "$src/dep"
printf 'seed=%s iterations=%s\n' "$seed" "$iterations"
echo '(owners (format 1) (own "." "app") (own "dep" "data"))' > "$dir/map"
echo '[package]' > "$src/dep/Cargo.toml"
state=$seed
while test "$i" -lt "$iterations"; do
    i=$((i+1))
    state=$(((state * 48271) % 2147483647))
    name="dep/data-$state"
    echo "$state" > "$src/$name"
    printf '[dependencies]\nlib={path="dep"}\n' > "$src/Cargo.toml"
    printf 'include_str!("%s");\n' "$name" > "$src/test.rs"
    printf '#include "%s"\n' "$name" > "$src/test.c"
    printf 'D=dep\ninclude $(D)/data-%s\n' "$state" > "$src/Makefile"
    printf 'open("%s")\n' "$name" > "$src/test.py"
    printf 'cat "%s"\n' "$name" > "$src/test.sh"
    printf 'builtins.readFile ./%s\n' "$name" > "$src/test.nix"
    printf 'INPUT(%s)\n' "$name" > "$src/test.ld"
    printf '%%include "%s"\n' "$name" > "$src/test.asm"
    set -- collect --root "$src" --owners "$dir/map"
    build/goose "$@" > "$dir/out"
    test "$(grep -c '^  (edge ' "$dir/out")" = 9
    for kind in cargo data-import c-include make-include python-read shell-read nix-read link-input asm-include; do
        grep -q "^  (edge \"app\" \"data\" $kind " "$dir/out"
    done
    set -- Cargo.toml test.rs test.c Makefile test.py test.sh test.nix test.ld test.asm
    shift $((state % 9))
    sed -i '/^\[dependencies\]/!s/dep/missing/' "$src/$1"
    status=0
    build/goose collect --root "$src" --owners "$dir/map" > "$dir/failure" 2> "$dir/err" || status=$?
    test "$status" = 2
    test ! -s "$dir/failure"
    rm "$src/$name"
done
trap - EXIT
rm -rf "$dir"
