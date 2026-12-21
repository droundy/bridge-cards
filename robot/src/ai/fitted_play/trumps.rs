//! Read weights saved before the trump table had one notrump entry per
//! play. Shared by the build (four-byte weights) and training (f64).

/// Each of ten plays used to have 64 suit entries alternating with 64
/// notrump entries. Only the first notrump entry could ever be used.
pub const REMOVED: usize = 10 * 63;

/// Keep the 64 suit entries followed by that one notrump entry, in both
/// the linear weights and the first layer. The rest of the network is
/// unchanged. Adam's moments have the same layout.
pub fn compact<T: Copy>(old: &[T], entries: usize, start: usize, width: usize) -> Vec<T> {
    let mut out = Vec::with_capacity(old.len() - REMOVED * (1 + width));
    let mut at = 0;
    for (base, stride) in [(0, 1), (entries, width)] {
        let first = base + start * stride;
        out.extend_from_slice(&old[at..first]);
        for play in 0..10 {
            let row = first + play * 128 * stride;
            for i in (0..128).step_by(2).chain([1]) {
                let offset = row + i * stride;
                out.extend_from_slice(&old[offset..offset + stride]);
            }
        }
        at = first + 10 * 128 * stride;
    }
    out.extend_from_slice(&old[at..]);
    out
}
