#!/bin/sh
# Check by default; --overwrite accepts a changed snapshot.
set -eu
case $#:${1:-} in
    0:|1:--overwrite) ;;
    *) echo "Usage: $0 [--overwrite]" >&2; exit 2 ;;
esac
cd "$(dirname "$0")/.."
out=testing/parser-bench/results.md
tmp=$(mktemp "$out.XXXXXX")
trap 'rm -f "$tmp"' EXIT
cargo run --locked --release --manifest-path testing/parser-bench/Cargo.toml -- --report > "$tmp"
if [ -f "$out" ] && cmp -s "$out" "$tmp"; then
    echo "Parser results match $out"
elif [ "${1:-}" = --overwrite ]; then
    mv "$tmp" "$out"
    echo "Updated $out"
else
    diff -u "$out" "$tmp" || :
    echo "Snapshot missing or changed; rerun with --overwrite to accept it." >&2
    exit 1
fi
