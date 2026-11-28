//! The fast-training contest: a [`Player`] that plays an entry's three play
//! models, which `contest-player` serves over its standard input and output,
//! and the referee's parts, which `contest-referee` uses to play every entry
//! against every other and score them by matchpoints.
//!
//! An entry is a declarer's model, which plays both the declarer's and the
//! dummy's cards, and two defenders' models, one for notrump contracts and
//! one for suit contracts.  The referee deals and bids each deal once, by
//! SAYC, and plays it at a table for every ordered pair of entries, one
//! declaring and one defending, the same entry included.  Before it asks a
//! player for a card, it deals the cards that player cannot see again at
//! random between the hands that hold them (see [`scramble`]), so that a
//! player can only use what it may see.

use super::{model_card, Model, SHAPES};
use crate::{Action, Bid, BiddingSystem, BridgeAi, GameState, Seat, Seated};
use bridge_deck::{Card, Cards};
use rand::rngs::StdRng;
use rand::seq::SliceRandom;
use rand::{Rng, SeedableRng};

/// An entry's three play models, which choose its cards.
pub struct Player {
    declarer: Model,
    notrump: Model,
    trumps: Model,
}

impl Player {
    /// Reads the declarer's, the notrump defenders' and the suit defenders'
    /// models from their files (see [`read_model`]).
    pub fn read(declarer: &str, notrump: &str, trumps: &str) -> Player {
        Player {
            declarer: read_model(declarer),
            notrump: read_model(notrump),
            trumps: read_model(trumps),
        }
    }

    /// The card to play in `game`, a game being played with a choice to make.
    pub fn card(&self, game: &GameState<()>) -> Card {
        let model = if game.turn() == game.find_declarer() {
            &self.declarer
        } else if matches!(game.highest_contract_bid(), Some(Bid::NT(_))) {
            &self.notrump
        } else {
            &self.trumps
        };
        model_card(model, game, &game.system.convention())
    }
}

/// Reads a play model from `path`, a snapshot of self-play: its weights,
/// one a line, in a file whose name ends with its shape, as in
/// `round-100-learner-1-v2.txt`.
pub(crate) fn read_model(path: &str) -> Model {
    let shape = path
        .strip_suffix(".txt")
        .and_then(|stem| SHAPES.iter().filter(|s| stem.ends_with(&format!("-{}", s.name))).max_by_key(|s| s.name.len()))
        .unwrap_or_else(|| panic!("{path}: the name of a snapshot must end with its shape and .txt"));
    let text = std::fs::read_to_string(path).unwrap_or_else(|e| panic!("{path}: {e}"));
    let params: Vec<f64> = text.lines().map(|l| l.trim().parse().unwrap_or_else(|_| panic!("{path}: not a number: {l}"))).collect();
    assert_eq!(params.len(), shape.size(), "{path}: the shape {} has {} weights", shape.name, shape.size());
    Model::with_params(shape, params)
}

/// The deals of the contest, from `seed`: the `count` first deals that are
/// not passed out, each bid by the robot by SAYC, with the dealer going
/// round as the board number does, ready for the opening lead.
pub fn deals(seed: u64, count: usize) -> Vec<GameState<()>> {
    let mut rng = StdRng::seed_from_u64(seed);
    let mut ai = BridgeAi::with_system(BiddingSystem::Sayc);
    let mut deals = Vec::new();
    let mut board = 0;
    while deals.len() < count {
        board += 1;
        let mut game = GameState::new();
        game.set_system(BiddingSystem::Sayc);
        let mut deck = Cards::ALL;
        let mut deal = || deck.pick_rng(&mut rng, 13).unwrap();
        let hands: Seated<Cards> = [deal(), deal(), deal(), deal()].into();
        game.hands = hands;
        game.original_hands = hands;
        // Board 1 is dealt by north, 2 by east, 3 by south and 4 by west.
        game.dealer = [Seat::West, Seat::North, Seat::East, Seat::South][board % 4];
        let mut bid = true;
        while let Some(seat) = game.bidder() {
            match ai.play(&game) {
                Action::Bid(bidder, call) if bidder == seat && game.bid_is_legal(seat, call) && game.bids.len() < 80 => {
                    game.bids.push(call)
                }
                _ => {
                    bid = false;
                    break;
                }
            }
        }
        let Some(declarer) = game.find_declarer().filter(|_| bid) else {
            continue;
        };
        game.lead = Some(declarer.next());
        deals.push(game);
    }
    deals
}

/// `game` as the player whose turn it is may see it: the cards that it cannot
/// see are dealt again at random between the hands that hold them, keeping
/// each hand's size and the suits it has shown out of.  Before the opening
/// lead that is the other three hands, and after it the two that are not the
/// player's or the dummy's.  A play model that reads only what it may see
/// plays the same in the game that this gives as in `game`.
pub fn scramble(game: &GameState<()>, rng: &mut StdRng) -> GameState<()> {
    let viewer = game.turn().expect("someone to play");
    let led = !game.played.is_empty() || !game.tricks.is_empty();
    let dummy = game.dummy().filter(|_| led);
    let hidden: Vec<Seat> =
        [Seat::South, Seat::West, Seat::North, Seat::East].into_iter().filter(|&s| s != viewer && Some(s) != dummy).collect();
    let mut unseen: Vec<Card> = hidden.iter().flat_map(|&s| game.hands[s]).collect();
    unseen.shuffle(rng);
    let mut room: Vec<usize> = hidden.iter().map(|&s| game.hands[s].len()).collect();
    let mut dealt = vec![Cards::EMPTY; hidden.len()];
    let may_hold = |k: usize, card: Card| !game.shown_out[hidden[k]].contains(card);
    // First the cards that only one hand may hold, then the rest, each to a
    // hand chosen in proportion to its room.
    let (forced, free): (Vec<Card>, Vec<Card>) =
        unseen.into_iter().partition(|&card| (0..hidden.len()).filter(|&k| may_hold(k, card)).count() == 1);
    for card in forced {
        let k = (0..hidden.len()).find(|&k| may_hold(k, card)).unwrap();
        dealt[k] += Cards::singleton(card);
        room[k] -= 1;
    }
    for card in free {
        let total: usize = (0..hidden.len()).filter(|&k| may_hold(k, card)).map(|k| room[k]).sum();
        let mut pick = rng.gen_range(0..total);
        let k = (0..hidden.len())
            .filter(|&k| may_hold(k, card))
            .find(|&k| {
                if pick < room[k] {
                    true
                } else {
                    pick -= room[k];
                    false
                }
            })
            .unwrap();
        dealt[k] += Cards::singleton(card);
        room[k] -= 1;
    }
    let mut seen = game.clone_game();
    for (k, &seat) in hidden.iter().enumerate() {
        let played = game.original_hands[seat] - game.hands[seat];
        seen.hands[seat] = dealt[k];
        seen.original_hands[seat] = dealt[k] + played;
    }
    seen
}

/// The tricks that the declarer took in `game`, a game that has been played.
pub fn declarer_tricks(game: &GameState<()>) -> usize {
    let declarer = game.find_declarer().unwrap();
    if matches!(declarer, Seat::North | Seat::South) {
        game.ns_tricks
    } else {
        game.ew_tricks
    }
}

/// The contract of `game`, as in `4S` or `3NTX`, and its declarer.
pub fn contract(game: &GameState<()>) -> String {
    let Some(last) = game.highest_contract_bid() else {
        return "passed".into();
    };
    let at = game.bids.iter().rposition(|&b| b == last).unwrap();
    let doubled = match game.bids[at..].iter().filter(|&&b| matches!(b, Bid::Double | Bid::Redouble)).count() {
        0 => "",
        1 => "X",
        _ => "XX",
    };
    let strain = match last {
        Bid::NT(level) => format!("{level}NT"),
        Bid::Suit(level, suit) => format!("{level}{}", ["C", "D", "H", "S"][suit as usize]),
        _ => unreachable!(),
    };
    format!("{strain}{doubled} by {:?}", game.find_declarer().unwrap())
}

/// The matchpoints of each entry from `tricks[deal][declaring][defending]`,
/// the declarer's tricks at each table: for declarer play, holding the
/// defence fixed, a table's result against each other declarer's on the same
/// deal scores 1 if better, ½ if the same and 0 if worse, averaged over
/// those other declarers and then over the defences; for defence, likewise
/// holding the declarer fixed.  Gives, for each entry, its mean declarer's
/// and defenders' matchpoints for each deal, so that their errors can be
/// taken over the deals.
pub fn matchpoints(tricks: &[Vec<Vec<usize>>]) -> Vec<(Vec<f64>, Vec<f64>)> {
    let n = tricks.first().map_or(0, |t| t.len());
    let beat = |a: usize, b: usize| match a.cmp(&b) {
        std::cmp::Ordering::Greater => 1.0,
        std::cmp::Ordering::Equal => 0.5,
        std::cmp::Ordering::Less => 0.0,
    };
    (0..n)
        .map(|e| {
            let mut declaring = Vec::new();
            let mut defending = Vec::new();
            for t in tricks {
                let mut d = 0.0;
                let mut f = 0.0;
                for fixed in 0..n {
                    for other in (0..n).filter(|&o| o != e) {
                        d += beat(t[e][fixed], t[other][fixed]);
                        // The defence does better when the declarer takes fewer.
                        f += beat(t[fixed][other], t[fixed][e]);
                    }
                }
                let count = (n * (n - 1)) as f64;
                declaring.push(d / count);
                defending.push(f / count);
            }
            (declaring, defending)
        })
        .collect()
}

impl GameState<()> {
    /// A copy of this game.  `GameState` is not `Clone`, since its
    /// connections are not.
    fn clone_game(&self) -> GameState<()> {
        serde_json::from_str(&serde_json::to_string(self).unwrap()).unwrap()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn scramble_keeps_what_the_player_sees() {
        let mut rng = StdRng::seed_from_u64(3);
        for mut game in deals(5, 20) {
            let mut moves = 0;
            while !game.hand_done {
                let viewer = game.turn().unwrap();
                let seen = scramble(&game, &mut rng);
                let dummy = game.dummy().filter(|_| moves > 0);
                for seat in [Seat::South, Seat::West, Seat::North, Seat::East] {
                    assert_eq!(seen.hands[seat].len(), game.hands[seat].len());
                    assert!((seen.hands[seat] & seen.shown_out[seat]).is_empty());
                    assert_eq!(seen.original_hands[seat] - seen.hands[seat], game.original_hands[seat] - game.hands[seat]);
                    if seat == viewer || Some(seat) == dummy {
                        assert_eq!(seen.hands[seat], game.hands[seat]);
                    }
                }
                assert_eq!(seen.hands.iter().fold(Cards::EMPTY, |a, &h| a + h), game.hands.iter().fold(Cards::EMPTY, |a, &h| a + h));
                assert_eq!(seen.could_be_played(), game.could_be_played());
                let legal: Vec<Card> = game.could_be_played().collect();
                game.play(legal[rng.gen_range(0..legal.len())]);
                moves += 1;
            }
        }
    }

    /// The play models choose the same card from the scrambled game as from
    /// the real one, so that no table reads a card its player cannot see.
    #[test]
    fn models_play_the_same_when_scrambled() {
        let mut rng = StdRng::seed_from_u64(4);
        let shapes = ["v2-big", "v2-trumps-history-later2", "v2-trumps-history-later2-roles"];
        let models: Vec<Model> =
            shapes.iter().enumerate().map(|(k, name)| Model::new(super::super::Shape::named(name).unwrap(), 10 + k as u64)).collect();
        let mut differ = 0;
        let mut asked = 0;
        for mut game in deals(6, 12) {
            let convention = game.system.convention();
            while !game.hand_done {
                let legal: Vec<Card> = game.could_be_played().collect();
                if legal.len() > 1 {
                    let seen = scramble(&game, &mut rng);
                    for model in &models {
                        asked += 1;
                        if model_card(model, &game, &convention) != model_card(model, &seen, &convention) {
                            differ += 1;
                        }
                    }
                }
                game.play(legal[rng.gen_range(0..legal.len())]);
            }
        }
        assert_eq!(differ, 0, "{differ} of {asked} choices differ");
    }

    #[test]
    fn matchpoints_of_a_better_declarer() {
        // Entry 0 takes one more trick as declarer than the others, against
        // every defence, and defends as they do.
        let t = vec![vec![vec![10, 10], vec![9, 9]]];
        let scores = matchpoints(&t);
        assert_eq!(scores[0].0, vec![1.0]);
        assert_eq!(scores[1].0, vec![0.0]);
        assert_eq!(scores[0].1, vec![0.5]);
        assert_eq!(scores[1].1, vec![0.5]);
    }
}
