#!/bin/sh
set -eu

root=$(mktemp -d "${TMPDIR:-/tmp}/post-rewrite-test.XXXXXX")
trap 'rm -rf "$root"' EXIT HUP INT TERM
script_dir=$(CDPATH='' cd -- "$(dirname -- "$0")" && pwd)
bare=$root/origin.git
work=$root/work
test_home=$root/home
mkdir -p "$test_home"

git init --bare -q "$bare"
git clone -q "$bare" "$work"
git -C "$work" config user.name Test
git -C "$work" config user.email test@example.invalid
ln -s "$script_dir/post-rewrite" "$work/.git/hooks/post-rewrite"

printf 'base\n' >"$work/file"
git -C "$work" add file
git -C "$work" commit -qm base
printf 'published\n' >>"$work/file"
git -C "$work" commit -qam published
git -C "$work" push -qu origin HEAD:main
git -C "$work" branch --set-upstream-to=origin/main >/dev/null

printf 'published amend\n' >>"$work/file"
published=$(HOME="$test_home" git -C "$work" commit -qam 'amend published' --amend 2>&1)
printf '%s\n' "$published" | grep -q 'already published on origin/main'
test -s "$test_home/.local/state/futon-clean/rewrite-warnings.log"

printf 'unpublished\n' >>"$work/file"
git -C "$work" commit -qam unpublished
printf 'unpublished amend\n' >>"$work/file"
unpublished=$(HOME="$test_home" git -C "$work" commit -qam 'amend unpublished' --amend 2>&1)
if printf '%s\n' "$unpublished" | grep -q 'already published'; then
  echo 'unpublished amend incorrectly warned' >&2
  exit 1
fi

# Restore the published history, then rewrite its pushed tip with rebase.
git -C "$work" reset -q --hard origin/main
base=$(git -C "$work" rev-parse origin/main^)
git -C "$work" checkout -qb alternate "$base"
printf 'alternate\n' >"$work/alternate"
git -C "$work" add alternate
git -C "$work" commit -qm alternate
alternate=$(git -C "$work" rev-parse HEAD)
git -C "$work" checkout -q main
rebased=$(HOME="$test_home" git -C "$work" rebase --onto "$alternate" "$base" main 2>&1)
printf '%s\n' "$rebased" | grep -q 'rebase rewrote commit.*already published on origin/main'

echo 'post-rewrite hook acceptance: PASS'
