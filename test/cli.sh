set -eu
p=build/policy.sexp
o=build/observations.sexp

expect() {
    status=0
    ./build/goose "$@" > build/stdout 2> build/stderr || status=$?
    test "$status" = "$want"
    printf '%s' "$out" > build/expected
    diff -u build/expected build/stdout
    printf '%s' "$err" > build/expected
    diff -u build/expected build/stderr
}

printf '%s\n' '(observations (format 1) (edge "a" "b" cargo "a/file" 3 1) (edge "b" "a" cargo "b/file" 1 2))' > "$o"
for mode in off warning error; do
    printf '(policy (format 1) (component "a") (component "b") (cycles %s) (allow "a" "b" cargo))\n' "$mode" > "$p"
    set -- --policy "$p" --observations "$o"
    want=0 out='Validated 2 observations.
' err=''
    expect validate "$@"
    want=1 out='' err='error[E201]: forbidden dependency b -> a (cargo)
  --> b/file:1:2
'
    cycle=''
    case "$mode" in
        warning) severity=warning code=W202 ;;
        error) severity=error code=E202 ;;
    esac
    if test "$mode" != off; then
        err="$err$severity[$code]: dependency cycle a -> b -> a
"
        cycle=',{"severity":"'"$severity"'","code":"'"$code"'","message":"dependency cycle a -> b -> a","location":null}'
    fi
    expect check "$@"
    err='' out='{"version":1,"exit":1,"diagnostics":[{"severity":"error","code":"E201","message":"forbidden dependency b -> a (cargo)","location":{"file":"b/file","line":1,"column":2}}'"$cycle"']}
'
    expect check --json "$@"
done
want=2 out='' err='error[E002]: invalid arguments (see goose --help)
'
expect check --policy "$p"
expect check "$@" --policy "$p"
want=4 err='error[E300]: cannot read build/missing
'
expect validate --policy build/missing --observations "$o"
printf '(policy\n' > "$p"
want=2 err='error[E001]: unclosed list
  --> build/policy.sexp:1:1
'
expect validate "$@"
printf '%s\n' '(policy (format 1) (component "a") (component "b") (cycles warning) (allow "a" "b" cargo) (allow "b" "a" cargo))' > "$p"
want=0 out='Checked 2 observations.
' err='warning[W202]: dependency cycle a -> b -> a
'
expect check "$@"

want=0 err='' out='{"version":1,"exit":0,"diagnostics":[]}
'
expect check --policy examples/policy.sexp --observations examples/observations.sexp --json
want=1 out='' err='error[E201]: forbidden dependency host-tests -> kernel (source-import)
  --> tools/host-tests/src/lib.rs:12:1
error[E201]: forbidden dependency host-tests -> kernel (source-import)
  --> tools/host-tests/src/lib.rs:26:1
'
expect check --policy examples/policy.sexp --observations examples/forbidden.sexp

tree=$(mktemp -d)
trap 'rm -rf "$tree"' EXIT
printf '(policy (format 1) (component "a") (component "b") (own "app" "a"))' > "$p"
printf '(owners (format 1) (own "lib" "b"))' > build/owners
mkdir "$tree/app" "$tree/lib"
echo '#[path="../lib/api.rs"] mod api;' > "$tree/app/main.rs"
touch "$tree/lib/api.rs"
set -- --root "$tree" --owners build/owners --policy "$p"
./build/goose collect "$@" > "$o"
want=1 out='' err='error[E201]: forbidden dependency a -> b (source-import)
  --> app/main.rs:1:1
'
expect check "$@"
expect check --policy "$p" --observations "$o"
rm "$tree/lib/api.rs"
want=2 err='error[E140]: missing dependency lib/api.rs
  --> app/main.rs:1:1
'
expect collect "$@"
ln -s "$tree/app" "$tree/lib/link"
err='error[E121]: symlink in inventory
  --> lib/link:1:1
'
expect collect "$@"

want=0 err='' out='Checked 1 observations.
'
expect check --root examples/source --owners examples/owners.sexp --policy examples/live.sexp

set -- --policy examples/live.sexp --root examples/source --owners examples/owners.sexp
./build/goose graph "$@" --format dot | grep -q '"app" -> "library"'
./build/goose stats "$@" --json | grep -q '"directedPairs":1'
./build/goose inspect app "$@" --json | grep -q '"fan-out":1'
./build/goose impact library "$@" --json | grep -q '"distance":1'
./build/goose explain library app "$@" --json | grep -q '"reachable":false'
./build/goose explain app library "$@" --alternatives --limit 1 | grep -q 'path: app -> library'
want=2 out='' err='error[E150]: unknown component missing
'
expect inspect missing "$@"

./build/goose collect "$@" > "$o"
./build/goose diff "$o" "$@" --fail-on-regression --json | grep -q '"changes":\[\]'
sed '/(allow /c\  )' examples/live.sexp > "$p"
set -- diff "$o" "$o" --before-policy examples/live.sexp --after-policy "$p"
./build/goose "$@" --json | grep -q '"regression":true'
want=2 out='' err='error[E151]: regression enforcement requires equivalent policies
'
expect "$@" --fail-on-regression
status=0
./build/goose "$@" --fail-on-regression --dangerously-enforce-across-different-policies --json \
    > build/result 2> build/warning || status=$?
test "$status" -eq 1
grep -q 'DANGER:' build/warning
grep -q '"override":true' build/result
grep -q '"cause":"policy"' build/result

# A failed write must not look like a policy violation.
if test -c /dev/full; then
    status=0
    ./build/goose stats --policy examples/live.sexp --observations "$o" > /dev/full 2> build/err || status=$?
    test "$status" -eq 4
    grep -q E302 build/err
fi
status=0
./build/goose graph --policy examples/live.sexp --observations build/no-input --json \
    > build/failure || status=$?
test "$status" -eq 4
grep -q '"exit":4' build/failure
./build/goose explain app library --policy examples/live.sexp --observations "$o" |
    grep -q 'app/main.rs:1:1'
status=0
./build/goose graph --format json --policy examples/live.sexp --observations build/no-input \
    > build/failure || status=$?
test "$status" -eq 4
grep -q '"exit":4' build/failure

set -- --policy examples/policy.sexp --observations examples/observations.sexp
./build/goose impact elf "$@" --json | grep -q '"component":"kernel","distance":1'
./build/goose explain kernel elf "$@" --alternatives --limit 10 | grep -q 'path: kernel -> elf'
./build/goose diff examples/observations.sexp examples/forbidden.sexp --policy examples/policy.sexp |
    grep -q 'regression: true'

./build/goose collect --root examples/source --owners examples/owners.sexp --collectors rust > build/subset
grep -q 'format 2' build/subset
set -- diff "$o" build/subset --policy examples/live.sexp --json
./build/goose "$@" > build/report 2>build/warn
grep -q '"coverageCompatible":false' build/report
status=0
./build/goose "$@" --fail-on-regression > build/report || status=$?
test "$status" = 2
grep -q E152 build/report
./build/goose "$@" --fail-on-regression --dangerously-enforce-across-different-coverage > build/report 2>build/warn
grep -q '"coverageOverride":true' build/report
grep -q DANGER build/warn

# Both enforcement guards are independent.
sed '/(allow /c\  )' examples/live.sexp > "$p"
set -- diff "$o" build/subset --before-policy examples/live.sexp --after-policy "$p" --fail-on-regression
for flag in --dangerously-enforce-across-different-policies --dangerously-enforce-across-different-coverage; do
    status=0
    ./build/goose "$@" "$flag" > build/report 2>build/warn || status=$?
    test "$status" = 2
done
status=0
./build/goose "$@" --dangerously-enforce-across-different-policies \
  --dangerously-enforce-across-different-coverage > build/report 2>build/warn || status=$?
test "$status" = 1
test "$(grep -c DANGER build/warn)" = 2

base=$(mktemp -d)
trap 'rm -rf "$base"' EXIT
mkdir -p "$base/src/a" "$base/src/b"
printf '(owners (format 1) (own "." "app") (own "a" "aa") (own "b" "bb"))\n' > "$base/owners"
printf '#include <demo.h>\n' > "$base/src/main.c"
touch "$base/src/a/demo.h" "$base/src/b/demo.h"
a='{"file":"main.c","directory":".","arguments":["cc","-Ia","-Ib"]}'
b='{"file":"main.c","directory":".","command":"cc -I b -I a"}'
set -- collect --root "$base/src" --owners "$base/owners" --compile-commands "$base/db"
printf '[%s,%s,%s]' "$a" "$b" "$a" > "$base/db"
./build/goose "$@" > "$base/first"
printf '[%s,%s]' "$b" "$a" > "$base/db"
./build/goose "$@" > "$base/second"
cmp "$base/first" "$base/second"
test "$(grep -c '^  (edge ' "$base/first")" = 2
grep -q 'c-include "main.c" 1 11' "$base/first"
printf 'include $(shell touch %s/marker)\n' "$base" > "$base/src/Makefile"
status=0
./build/goose "$@" > "$base/out" 2>"$base/err" || status=$?
test "$status" = 2 && test ! -s "$base/out" && test ! -e "$base/marker" || exit 1
printf 'malformed' > "$base/db"
status=0
./build/goose "$@" > "$base/out" 2>"$base/err" || status=$?
test "$status" = 2
grep -q 'malformed compilation database' "$base/err"

# A changed assignment of the same contexts must invalidate enforcement.
touch "$base/src/other.c"
for pair in 'main other' 'other main'; do
    set -- $pair
    printf '[{"directory":".","file":"%s.c","arguments":["cc","-Ia"]},{"directory":".","file":"%s.c","arguments":["cc","-Ib"]}]' "$1" "$2" > "$base/db"
    ./build/goose collect --root "$base/src" --owners "$base/owners" --collectors c \
        --compile-commands "$base/db" > "$base/$1"
done
printf '(policy (format 1) (component "app") (component "aa") (component "bb"))' > "$base/policy"
for input in saved live; do
    set -- "$base/other"
    if test "$input" = live; then
        set -- --root "$base/src" --owners "$base/owners" --collectors c --compile-commands "$base/db"
    fi
    status=0
    build/goose diff "$base/main" "$@" --policy "$base/policy" --fail-on-regression 2>"$base/err" || status=$?
    test "$status" = 2
    grep -q E152 "$base/err"
done

mkdir "$base/empty"
set -- coverage --root "$base/empty" --owners "$base/owners"
build/goose "$@" | grep -q 'uniqueFiles: 0'
printf '#include "shared.h"\n' > "$base/empty/code.S"
touch "$base/empty/shared.h"
build/goose "$@" --json > "$base/report"
grep -q '"uniqueFiles":2' "$base/report"
grep -q '"asm":1,"c":2' "$base/report"
grep -q '"resolvedEdges":1' "$base/report"
echo 'open(path)' > "$base/empty/file.py"
status=0
build/goose "$@" --json > "$base/report" || status=$?
test "$status" = 2
grep -q '"complete":false,"unresolved":\[{"code":"E162"' "$base/report"
status=0
build/goose "$@" --collectors invalid --json > "$base/report" || status=$?
test "$status" = 2
grep -q E160 "$base/report"

if test -c /dev/full; then
    status=0
    build/goose collect --root examples/source --owners examples/owners.sexp > /dev/full 2>"$base/err" || status=$?
    test "$status" = 4
fi
