//! An entry's three play models as one [`Player`], which `bid-data` plays
//! its deals' opening leads (and, when it plays them out, every card) with,
//! and the parts of the fast-training contest that the data and the tests
//! still use: its deals ([`deals`]), and [`scramble`], which deals the cards
//! that a player cannot see again at random between the hands that hold
//! them, so that a player can only use what it may see.  The contest's
//! binaries, which played every entry against every other, are gone.

use super::{model_card, Model, SHAPES};
use crate::ai::Convention;
#[cfg(test)]
use crate::{Action, BiddingSystem, BridgeAi, Seated};
use crate::{Bid, GameState, Seat};
use bridge_deck::{Card, Cards};
use rand::rngs::StdRng;
use rand::seq::SliceRandom;
use rand::Rng;
#[cfg(test)]
use rand::SeedableRng;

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

    /// The card to play in `game`, a game being played with a choice to
    /// make, with what the calls show read by `convention`.
    pub(crate) fn card_by(&self, game: &GameState<()>, convention: &Convention) -> Card {
        let model = if game.turn() == game.find_declarer() {
            &self.declarer
        } else if matches!(game.highest_contract_bid(), Some(Bid::NT(_))) {
            &self.notrump
        } else {
            &self.trumps
        };
        model_card(model, game, convention)
    }
}

/// Reads a play model from `path`, a snapshot of self-play: its weights,
/// one a line, in a file whose name ends with its shape, as in
/// `round-100-learner-1-v2.txt`.
pub(crate) fn read_model(path: &str) -> Model {
    let shape = path
        .strip_suffix(".txt")
        .and_then(|stem| {
            SHAPES
                .iter()
                .filter(|s| stem.ends_with(&format!("-{}", s.name)))
                .max_by_key(|s| s.name.len())
        })
        .unwrap_or_else(|| {
            panic!("{path}: the name of a snapshot must end with its shape and .txt")
        });
    let text = std::fs::read_to_string(path).unwrap_or_else(|e| panic!("{path}: {e}"));
    let params: Vec<f64> = text
        .lines()
        .map(|l| {
            l.trim()
                .parse()
                .unwrap_or_else(|_| panic!("{path}: not a number: {l}"))
        })
        .collect();
    assert_eq!(
        params.len(),
        shape.size(),
        "{path}: the shape {} has {} weights",
        shape.name,
        shape.size()
    );
    Model::with_params(shape, params)
}

#[cfg(test)]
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
                Action::Bid(bidder, call)
                    if bidder == seat && game.bid_is_legal(seat, call) && game.bids.len() < 80 =>
                {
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
    let hidden: Vec<Seat> = Seat::ALL
        .into_iter()
        .filter(|&s| s != viewer && Some(s) != dummy)
        .collect();
    let mut unseen: Vec<Card> = hidden.iter().flat_map(|&s| game.hands[s]).collect();
    unseen.shuffle(rng);
    let mut room: Vec<usize> = hidden.iter().map(|&s| game.hands[s].len()).collect();
    let mut dealt = vec![Cards::EMPTY; hidden.len()];
    let may_hold = |k: usize, card: Card| !game.shown_out[hidden[k]].contains(card);
    // First the cards that only one hand may hold, then the rest, each to a
    // hand chosen in proportion to its room.
    let (forced, free): (Vec<Card>, Vec<Card>) = unseen
        .into_iter()
        .partition(|&card| (0..hidden.len()).filter(|&k| may_hold(k, card)).count() == 1);
    for card in forced {
        let k = (0..hidden.len()).find(|&k| may_hold(k, card)).unwrap();
        dealt[k] += Cards::singleton(card);
        room[k] -= 1;
    }
    for card in free {
        let total: usize = (0..hidden.len())
            .filter(|&k| may_hold(k, card))
            .map(|k| room[k])
            .sum();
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
                for seat in Seat::ALL {
                    assert_eq!(seen.hands[seat].len(), game.hands[seat].len());
                    assert!((seen.hands[seat] & seen.shown_out[seat]).is_empty());
                    assert_eq!(
                        seen.original_hands[seat] - seen.hands[seat],
                        game.original_hands[seat] - game.hands[seat]
                    );
                    if seat == viewer || Some(seat) == dummy {
                        assert_eq!(seen.hands[seat], game.hands[seat]);
                    }
                }
                assert_eq!(
                    seen.hands.iter().fold(Cards::EMPTY, |a, &h| a + h),
                    game.hands.iter().fold(Cards::EMPTY, |a, &h| a + h)
                );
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
        let shapes = [
            "v2-big",
            "v2-trumps-history-later2",
            "v2-trumps-history-later2-roles",
        ];
        let models: Vec<Model> = shapes
            .iter()
            .enumerate()
            .map(|(k, name)| Model::new(super::super::Shape::named(name).unwrap(), 10 + k as u64))
            .collect();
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
                        if model_card(model, &game, &convention)
                            != model_card(model, &seen, &convention)
                        {
                            differ += 1;
                        }
                    }
                }
                game.play(legal[rng.gen_range(0..legal.len())]);
            }
        }
        assert_eq!(differ, 0, "{differ} of {asked} choices differ");
    }
}
