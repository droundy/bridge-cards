# Repository guidance

Read the relevant sections of `CLAUDE.md` for the workspace layout, architecture, and specialized workflows. It is the detailed project guide; avoid loading unrelated sections for a narrow task.

## Build and test

- For the regular native test suite, start with `cargo test -p bridge-deck -p bridge-solver -p bridge-game -p bridge-player -p wording`. Avoid `cargo test --workspace` until the robot WASM package exists: `abridge` embeds `bridge-player/pkg/robot.js` and `bridge-player/pkg/robot_bg.wasm`.
- To build that package, run `wasm-pack build --target web --no-typescript --release` from `bridge-player/`.
- Tests that fit data, deal or solve many hands, benchmarks, and other `#[ignore]` tests can be expensive. Run them only when the task calls for them and follow their documented environment variables and prerequisites.
- `prek run --all-files` runs the repository's quick checks. CI runs workspace clippy with warnings denied and the full workspace test suite after building the robot for WASM.

## Deployment

`deploy.sh` copies a build to the production host and deploys it immediately. Do not run it unless the user explicitly asks for deployment.
