#!/bin/bash

# Stops with a clear message unless wasm-pack is at least the version that CI
# pins (.github/workflows/warnings.yml).  Older ones, such as 0.9.1, bundle a
# wasm-opt that cannot read the wasm that today's Rust and wasm-bindgen write,
# and fail with "Only 1 table definition allowed in MVP".

set -e

wanted=0.15.1
found=$(wasm-pack --version 2>/dev/null | awk '{print $2}') || true

if [ -z "$found" ]; then
    echo "wasm-pack is not installed: cargo install wasm-pack --version $wanted --locked" >&2
    exit 1
fi

if [ "$(printf '%s\n%s\n' "$wanted" "$found" | sort -V | head -n1)" != "$wanted" ]; then
    echo "wasm-pack $found is too old to build the robot; $wanted or newer is needed:" >&2
    echo "    cargo install wasm-pack --version $wanted --locked" >&2
    exit 1
fi
