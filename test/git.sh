set -eu
repo=$(mktemp -d)
trap 'rm -rf "$repo"' EXIT
export HOME="$repo" GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null
git init -q "$repo"
git -C "$repo" config user.email test@example.org
git -C "$repo" config user.name fixture
echo committed > "$repo/one.rs"
git -C "$repo" add one.rs
git -C "$repo" commit --no-gpg-sign -qm initial
echo ignored > "$repo/one.rs"
echo staged > "$repo/two.rs"
git -C "$repo" add two.rs
echo edited > "$repo/two.rs"
echo untracked > "$repo/three.rs"
GOOSE_FIXTURE="$repo" ./build/unit
git init -q "$repo/sub"
echo nested > "$repo/sub/lib.rs"
git -C "$repo/sub" add lib.rs
GOOSE_NESTED="$repo" ./build/unit
git -C "$repo" add -N three.rs
GOOSE_INTENT="$repo" ./build/unit

# New content exists only in the index. Removing it from the worktree
# cannot hide an edge, and removing it from the index must remove the edge.
git -C "$repo" reset -q -- three.rs
echo 'include_str!("one.rs");' > "$repo/two.rs"
git -C "$repo" add two.rs
rm "$repo/two.rs"
echo '(owners (format 1) (own "." "app") (own "one.rs" "library"))' > "$repo/map"
set -- collect --root "$repo" --owners "$repo/map"
cp "$repo/.git/index" "$repo/before"
./build/goose "$@" > "$repo/out"
grep -q 'edge "app" "library" data-import "two.rs" 1 1' "$repo/out"
cmp "$repo/before" "$repo/.git/index"
git -C "$repo" rm --cached -q two.rs
./build/goose "$@" > "$repo/out"
if grep -q '(edge ' "$repo/out"; then exit 1; fi

# Construct an unmerged index without initiating a merge.
oid=$(git -C "$repo" rev-parse HEAD:one.rs)
printf '100644 %s 2\tconflict.rs\n100644 %s 3\tconflict.rs\n' "$oid" "$oid" |
    git -C "$repo" update-index --index-info
status=0
./build/goose "$@" > "$repo/out" 2> "$repo/err" || status=$?
test "$status" -eq 2
test ! -s "$repo/out"
grep -q 'unmerged entry' "$repo/err"

# Inject a deterministic subprocess failure regardless of installed Git.
mkdir -p "$repo/bin"
printf "#!%s\\nexit 23\\n" "$(command -v sh)" > "$repo/bin/git"
chmod +x "$repo/bin/git"
status=0
PATH="$repo/bin" ./build/goose stats --policy examples/live.sexp --root "$repo" \
    --json > "$repo/out" 2> "$repo/err" || status=$?
test "$status" -eq 4
grep -q E301 "$repo/out"

# Simulate a truncated blob without creating an invalid repository.
printf '#!%s\n' "$(command -v sh)" > "$repo/bin/git"
cat >> "$repo/bin/git" <<'SH'
case "$*" in
  *ls-files*) printf '100644 abc 0\tone.rs\000a\nb\nc\nd\nflags: 0\n' ;;
  *cat-file*) read -r id; printf '%s blob 123\nshort' "$id" ;;
  *) exit 23 ;;
esac
SH
status=0
PATH="$repo/bin" build/goose coverage --root "$repo" --owners examples/owners.sexp \
  --json > "$repo/out" || status=$?
test "$status" = 4
grep -q 'incomplete Git blob' "$repo/out"
grep -q '"complete":false' "$repo/out"

# A repeated object is read once, while evidence retains both paths.
printf '#!%s\n' "$(command -v sh)" > "$repo/bin/git"
cat >> "$repo/bin/git" <<'SH'
case "$*" in
  *ls-files*) for f in one.rs two.rs; do
    printf '100644 abc 0\t%s\000a\nb\nc\nd\nflags: 0\n' "$f"
  done ;;
  *cat-file*) read -r id; printf '%s blob 0\n\n' "$id"
    if read -r duplicate; then exit 22; fi ;;
esac
SH
printf '(owners (format 1) (own "." "app"))' > "$repo/map"
PATH="$repo/bin" build/goose coverage --root "$repo" --owners "$repo/map" --json > "$repo/out"
grep -q '"uniqueFiles":2' "$repo/out"
