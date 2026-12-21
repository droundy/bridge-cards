//! Puts the play model where the build includes it, from the play model file
//! `src/ai/play_model.bin`, which is not kept in git (see `fetch-play-model.sh`
//! and `src/ai/fitted_play/model_file.rs`).  What is included is the game's
//! model as the file holds it: the length of the name of its shape as a
//! little-endian `u32`, that name, the number of its weights as a `u32`, and
//! the weights as `f32`s, which is what follows the round and the numbers of
//! learners and past models in a play model file.  With no
//! file, or one that is cut short, nothing is included, and the model's
//! player plays as the robot does.

#[path = "src/ai/fitted_play/trumps.rs"]
mod trumps;

fn main() {
    let source = std::path::Path::new("src/ai/play_model.bin");
    println!("cargo:rerun-if-changed={}", source.display());
    let out = std::path::Path::new(&std::env::var("OUT_DIR").unwrap()).join("play_model.bin");
    let bytes = std::fs::read(source).unwrap_or_default();
    let number = |at: usize| -> Option<usize> {
        Some(u32::from_le_bytes(bytes.get(at..at + 4)?.try_into().unwrap()) as usize)
    };
    let model = if bytes.starts_with(b"PLAYMDL2") {
        (|| {
            let length = number(20)?;
            let n = number(24 + length)?;
            let model = bytes.get(20..28 + length + 4 * n)?;
            // Compact the published v2-big release here so the unused
            // weights never reach the browser. Its 5,980 entries have
            // Trumps after the 2,900 base entries and 360 of Later.
            if &bytes[24..24 + length] == b"v2-big" && n == 391_388 {
                let weights = bytes[28 + length..28 + length + 4 * n].as_chunks::<4>().0;
                let compact = trumps::compact(weights, 5980, 2900 + 360, 64);
                let mut result = bytes[20..24 + length].to_vec();
                result.extend((compact.len() as u32).to_le_bytes());
                result.extend_from_slice(compact.as_flattened());
                return Some(result);
            }
            Some(model.to_vec())
        })()
    } else {
        if !bytes.is_empty() {
            println!(
                "cargo:warning={} is not a play model file, so the robot is built without the play model",
                source.display()
            );
        }
        Some(Vec::new())
    };
    let model = model.unwrap_or_else(|| {
        println!(
            "cargo:warning={} is cut short, so the robot is built without the play model",
            source.display()
        );
        Vec::new()
    });
    std::fs::write(out, model).unwrap();
}
