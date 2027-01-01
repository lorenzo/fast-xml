#!/usr/bin/env bash
# How many instructions the benchmarks of bench/Costs.hs take now, against
# another commit: scripts/instructions.sh [COMMIT], by default main. It stops
# with an error if any group takes over 0.5% more.
#
# lynceus counts them with the processor, which most virtual machines do not
# allow. This counts with valgrind, which works everywhere on Linux. Each count
# includes making the input, so small changes look a little smaller.
set -euo pipefail
cd "$(dirname "$0")/.."

base=$(git rev-parse --verify "${1:-main}^{commit}")
tmp=$(mktemp -d)
trap 'git worktree remove --force "$tmp/base" 2>/dev/null || true; rm -rf "$tmp"' EXIT
git worktree add -q --detach "$tmp/base" "$base"

packages="fast-xml fast-html"
folder() { if [ "$1" = fast-xml ]; then echo .; else echo "$1"; fi; }

# the programs of the commit in folder $1, as $tmp/$2-<package>
build() (
    cd "$1"
    for p in $packages; do
        cabal build -v0 --builddir="$tmp/dist-$2" "$p-costs"
        ln -s "$(cabal list-bin -v0 --builddir="$tmp/dist-$2" "$p-costs")" "$tmp/$2-$p"
    done
)

count() {
    (cd "$(folder "$2")" && valgrind --tool=callgrind --callgrind-out-file=/dev/null "$tmp/$1-$2" --match "$3" +RTS -V0 -xr8g 2>&1) |
        sed -n 's/.*Collected : \([0-9]*\).*/\1/p'
}

for p in $packages; do
    if [ ! -f "$tmp/base/$(folder "$p")/bench/Costs.hs" ]; then
        echo "$base has no bench/Costs.hs for $p: nothing to compare with"
        exit 0
    fi
done
build "$tmp/base" old
build . new

worse=0
for p in $packages; do
    for g in $(sed -n 's/^\([a-z]*\) *[0-9][0-9]* .*/\1/p' "$(folder "$p")/bench/costs.record" | sort -u); do
        count old "$p" "$g" > "$tmp/o" &
        count new "$p" "$g" > "$tmp/n"
        wait $!
        awk -v name="$p $g" -v o="$(cat "$tmp/o")" -v n="$(cat "$tmp/n")" 'BEGIN {
            change = 100 * (n / o - 1)
            printf "%-20s %9.2f M  %+.3f%%\n", name, n / 1e6, change
            exit change > 0.5
        }' || worse=1
    done
done
exit $worse
