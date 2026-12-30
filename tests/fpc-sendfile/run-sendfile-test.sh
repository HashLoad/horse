#!/bin/sh
# SendFile integrity, THorse.Use on both routers and cookie Max-Age mapping.
# Extra arguments go to FPC, e.g. -dHORSE_PROVIDER_EPOLL.
set -eu

test_dir=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
out=$(mktemp -d /tmp/horse-sendfile.XXXXXX)
pid=
trap 'if [ -n "$pid" ]; then kill -9 "$pid" 2>/dev/null || true; fi; rm -rf "$out"' EXIT

cd "$test_dir"
fpc -B -Mdelphi -Sh -Fu../../src -FU"$out" -FE"$out" "$@" SendFileCheck.dpr
head -c 30000000 /dev/urandom > "$out/big.bin"
: > "$out/empty.bin"

port=19310
for router in tree radix; do
  for file in big empty; do
    port=$((port + 1))
    "$out/SendFileCheck" "$port" "$router" "$out/$file.bin" > "$out/log" 2>&1 &
    pid=$!
    sleep 1
    curl -sS --max-time 60 --limit-rate 20M -D "$out/headers" -o "$out/got.bin" "http://127.0.0.1:$port/file"
    cmp "$out/$file.bin" "$out/got.bin"
    grep -qi '^content-type: application/x-test' "$out/headers"
    grep -qi '^x-global: 1' "$out/headers"
    code=$(curl -sS --max-time 10 -D "$out/headers" -o /dev/null -w '%{http_code}' "http://127.0.0.1:$port/missing")
    [ "$code" = 404 ]
    grep -qi '^x-global: 1' "$out/headers"
    kill -9 "$pid"
    wait "$pid" 2>/dev/null || true
    pid=
    echo "PASS $router $file"
  done
done
