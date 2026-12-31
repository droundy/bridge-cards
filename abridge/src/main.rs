use clap::Parser;

/// The deployed server is built for musl, whose allocator is slow.
#[cfg(target_env = "musl")]
#[global_allocator]
static ALLOCATOR: mimalloc::MiMalloc = mimalloc::MiMalloc;

#[tokio::main]
async fn main() {
    let config = abridge::Config::parse();
    abridge::serve_abridge(config).await;
}
