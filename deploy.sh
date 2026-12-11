#!/bin/bash

set -ev

./fetch-play-model.sh --exact
# The robots play the cards by the play model, so never ship without it.
test -s robot/src/ai/play_model.bin || { echo "There is no play model to deploy." >&2; exit 1; }

./check-wasm-pack.sh
cd robot
wasm-pack build --target web --no-typescript --release
cd ..

cargo build -p abridge --release

cargo build -p abridge --release --target x86_64-unknown-linux-musl

strip target/x86_64-unknown-linux-musl/release/abridge

upx target/x86_64-unknown-linux-musl/release/abridge

scp target/x86_64-unknown-linux-musl/release/abridge droundy@abridgegame.com:abridge.new

ssh -l droundy abridgegame.com mv -v abridge.new abridge
