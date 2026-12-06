#!/bin/bash

set -ev

./fetch-play-model.sh || echo "Building without the play model, so the robots play the cards by searching instead."

cd robot
wasm-pack build --target web --no-typescript --release
cd ..
cargo run -p abridge --release