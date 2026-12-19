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
