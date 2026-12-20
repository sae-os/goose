set -eu
dir=$(mktemp -d)
trap 'rm -rf "$dir"' EXIT
export GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null
printf '(owners (format 1) (own "." "app") (own "data.txt" "data") (own "dep" "data"))\n' > "$dir/map"
printf '(policy (format 1) (component "app") (component "data"))\n' > "$dir/policy"
printf 'files\tmode\tbinary\toperation\tedges\tseconds\tpeak_kib\n'
measure() {
    op=$1
    shift
    env time -f '%e\t%M' -o "$dir/time" "$exe" "$@" > "$dir/$op"
    printf '%s\t%s\t%s\t%s\t%s\t' "$n" "$mode" "$exe" "$op" "$expected"
    cat "$dir/time"
}
for n in 100 1000 10000 100000; do
    src="$dir/$n"
    mkdir -p "$src/dep" "$src/app"
    build/mixed "$src" "$((n-3))"
    printf '[workspace]\nmembers=["app","dep"]\n[workspace.dependencies]\ndep={path="dep"}\n' > "$src/Cargo.toml"
    printf '[dependencies]\ndep.workspace=true\n' > "$src/app/Cargo.toml"
    printf '[package]\nname="dep"\nversion="1.0.0"\n' > "$src/dep/Cargo.toml"
    expected=$((n-2))
    for mode in filesystem index; do
        if test "$mode" = index; then
            git -C "$src" init -q
            git -C "$src" add .
        fi
        for exe in "$BASELINE" build/goose; do
            measure collect collect --root "$src" --owners "$dir/map"
            grep '^  (edge ' "$dir/collect" > "$dir/edges"
            test "$(wc -l < "$dir/edges")" -eq "$expected"
            if test "$exe" = "$BASELINE"; then cp "$dir/edges" "$dir/ref"; else cmp "$dir/ref" "$dir/edges"; fi
            for op in validate stats; do
                measure "$op" "$op" --policy "$dir/policy" --observations "$dir/collect" --json
                if test "$exe" = "$BASELINE"; then cp "$dir/$op" "$dir/ref-$op"; else cmp "$dir/ref-$op" "$dir/$op"; fi
            done
        done
    done
done
