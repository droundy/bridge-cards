#!/bin/bash

set -ev

./fetch-play-model.sh || echo "Building without the play model, so the robots play the cards by searching instead."

./check-wasm-pack.sh
cd bridge-player
wasm-pack build --target web --no-typescript --release
cd ..
cargo run -p abridge --release