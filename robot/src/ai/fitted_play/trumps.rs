//! Read weights saved before the trump table had one notrump entry per
//! play. Shared by the build (four-byte weights) and training (f64).

/// How many plays the trump table has entries for, which the lib checks
/// against its own `PLAYS`.
pub const PLAYS: usize = 10;

/// What the table of each play had: 64 suit entries alternating with 64
/// notrump entries.
const OLD_PER_PLAY: usize = 128;

/// Each play used to have 64 suit entries alternating with 64 notrump
/// entries. Only the first notrump entry could ever be used.
pub const REMOVED: usize = PLAYS * 63;

/// The published `v2-big` release, which the build script compacts, so that
/// the browser does not download weights that nothing reads. The lib checks
/// these against `V2_BIG` when it is compiled, and a test checks the weight
/// count that the build script tells the release by.
/// The entries of its tables, with the trump table's 128 a play.
pub const RELEASE_ENTRIES: usize = 5980;
/// Where its trump table starts: after the base tables and `Later`.
pub const RELEASE_TRUMPS_AT: usize = 2900 + 360;
/// The units of its first layer.
pub const RELEASE_WIDTH: usize = 64;

/// Keep the 64 suit entries followed by that one notrump entry, in both
/// the linear weights and the first layer. The rest of the network is
/// unchanged. Adam's moments have the same layout.
pub fn compact<T: Copy>(old: &[T], entries: usize, start: usize, width: usize) -> Vec<T> {
    let mut out = Vec::with_capacity(old.len() - REMOVED * (1 + width));
    let mut at = 0;
    for (base, stride) in [(0, 1), (entries, width)] {
        let first = base + start * stride;
        out.extend_from_slice(&old[at..first]);
        for play in 0..PLAYS {
            let row = first + play * OLD_PER_PLAY * stride;
            for i in (0..OLD_PER_PLAY).step_by(2).chain([1]) {
                let offset = row + i * stride;
                out.extend_from_slice(&old[offset..offset + stride]);
            }
        }
        at = first + PLAYS * OLD_PER_PLAY * stride;
    }
    out.extend_from_slice(&old[at..]);
    out
}
