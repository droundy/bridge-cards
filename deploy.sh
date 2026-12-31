#!/bin/bash

set -ev

./fetch-play-model.sh --exact
# The robots play the cards by the play model, so never ship without it.
test -s bridge-player/src/ai/play_model.bin || { echo "There is no play model to deploy." >&2; exit 1; }

# The server is built for x86-64-v2 (.cargo/config.toml), and would not even
# start on a host without its instructions.
flags=" $(ssh -l droundy abridgegame.com grep -m1 ^flags /proc/cpuinfo) "
for flag in cx16 lahf_lm popcnt sse4_1 sse4_2 ssse3; do
    [[ $flags == *" $flag "* ]] || { echo "abridgegame.com lacks $flag, which x86-64-v2 needs." >&2; exit 1; }
done

./check-wasm-pack.sh
cd bridge-player
wasm-pack build --target web --no-typescript --release
cd ..

cargo build -p abridge --release

cargo build -p abridge --release --target x86_64-unknown-linux-musl

strip target/x86_64-unknown-linux-musl/release/abridge

upx target/x86_64-unknown-linux-musl/release/abridge

scp target/x86_64-unknown-linux-musl/release/abridge droundy@abridgegame.com:abridge.new

ssh -l droundy abridgegame.com mv -v abridge.new abridge
