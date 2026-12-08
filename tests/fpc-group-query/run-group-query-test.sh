#!/bin/sh
set -eu

# Regression test for issue #634: IHorseCoreGroup<T>.Query was missing,
# causing E2003 "identifier idents no member 'Query'" on Lazarus 4.8 / FPC.

test_dir=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
output_dir=$(mktemp -d /tmp/horse-group-query.XXXXXX)

cd "$test_dir"
source_dir=${HORSE_TEST_SOURCE:-../../src}

fpc -B -Mdelphi -Sh \
    -Fu"$source_dir" -FU"$output_dir" -FE"$output_dir" "$@" \
    GroupQueryCheck.dpr

"$output_dir/GroupQueryCheck"
