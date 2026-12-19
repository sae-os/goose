set -eu
base=$(mktemp -d)
trap 'rm -rf "$base"' EXIT
printf 'components\tcommand\tseconds\tpeak_kib\n'
for n in 100 1000 10000; do
    build/analysis "$n" "$base"
    for cmd in stats impact diff; do
        case "$cmd" in
            stats) set -- stats --observations "$base/obs" ;;
            impact) set -- impact n0 --observations "$base/obs" ;;
            diff) set -- diff "$base/obs" "$base/obs" --fail-on-regression --dangerously-enforce-across-different-coverage ;;
        esac
        env time -f '%e\t%M' -o "$base/time" build/goose "$@" \
            --policy "$base/policy" --json > "$base/out"
        case "$cmd" in
            stats) grep -q "\"directedPairs\":$((n-1))," "$base/out" ;;
            impact) test "$(grep -o '"distance":' "$base/out" | wc -l)" -eq "$((n-1))" ;;
            diff) grep -q '"changes":\[\]' "$base/out" ;;
        esac
        printf '%s\t%s\t' "$n" "$cmd"
        cat "$base/time"
    done
done
