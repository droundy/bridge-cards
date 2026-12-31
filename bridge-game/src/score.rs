//! The score of a contract, and the IMPs of a difference of scores.
use bridge_deck::Suit;

/// The score of the declaring side of a contract of `level` in `strain`,
/// `doubled` or not, that takes `tricks` tricks, when the declaring side is
/// `vulnerable` or not.
pub fn score(vulnerable: bool, level: usize, strain: Option<Suit>, doubled: bool, tricks: usize) -> i32 {
    score_times(vulnerable, level, strain, if doubled { 2 } else { 1 }, tricks)
}

/// [`score`] for a contract that counts `times` over: 1, 2 when doubled or 4
/// when redoubled.  This is the one scorer of contracts: the table's results,
/// the robot's comparison after a hand, its points formula and its
/// judgement all score with it.
pub fn score_times(vulnerable: bool, level: usize, strain: Option<Suit>, times: i32, tricks: usize) -> i32 {
    let doubled = times > 1;
    let need = level + 6;
    // What a trick is worth beyond the contract when doubled, and what one
    // down costs undoubled.
    let unit = if vulnerable { 100 } else { 50 };
    if tricks < need {
        let down = (need - tricks) as i32;
        return if !doubled {
            -unit * down
        } else if vulnerable {
            // 200 for the first, then 300 each.
            -(200 + 300 * (down - 1)) * times / 2
        } else {
            // 100 for the first, 200 each for the next two, then 300 each.
            -(100 + 200 * (down - 1).min(2) + 300 * (down - 3).max(0)) * times / 2
        };
    }
    let per = match strain {
        None | Some(Suit::Hearts | Suit::Spades) => 30,
        Some(_) => 20,
    };
    let contracted = times * (per * level as i32 + if strain.is_none() { 10 } else { 0 });
    let over = (tricks - need) as i32 * if doubled { unit * times } else { per };
    let (game, small_slam, grand_slam) = if vulnerable { (500, 750, 1500) } else { (300, 500, 1000) };
    let bonus = if contracted >= 100 { game } else { 50 };
    let slam = match level {
        6 => small_slam,
        7 => grand_slam,
        _ => 0,
    };
    contracted + over + bonus + slam + if doubled { 25 * times } else { 0 }
}

/// International match points for a difference of `points`.
pub fn imps(points: i32) -> i32 {
    const STEPS: [i32; 24] =
        [20, 50, 90, 130, 170, 220, 270, 320, 370, 430, 500, 600, 750, 900, 1100, 1300, 1500, 1750, 2000, 2250, 2500, 3000, 3500, 4000];
    let n = STEPS.partition_point(|&s| s <= points.abs()) as i32;
    n * points.signum()
}

