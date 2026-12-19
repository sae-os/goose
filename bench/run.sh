set -eu
base=$(mktemp -d)
trap 'rm -rf "$base"' EXIT
printf '(owners (format 1) (own "." "app") (own "data.txt" "data"))\n' > "$base/owners"
printf 'files\tobservations\tseconds\tpeak_kib\n'
for n in 100 1000 10000 100000; do
    mkdir "$base/$n"
    build/generate "$base/$n" "$n"
    env time -f '%e\t%M' -o "$base/stats" build/goose collect \
        --root "$base/$n" --owners "$base/owners" > "$base/edges"
    actual=$(grep -c '^  (edge "app" "data" data-import ' "$base/edges")
    test "$actual" -eq "$n"
    printf '%s\t%s\t' "$n" "$actual"
    cat "$base/stats"
done
