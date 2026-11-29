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
/// the declarer's tricks at each table that was played: for declarer play,
/// holding the defence fixed, a table's result against each other
/// declarer's on the same deal scores 1 if better, ½ if the same and 0 if
/// worse, averaged over those comparisons; for defence, likewise holding the
/// declarer fixed.  Gives, for each entry, its mean declarer's and
/// defenders' matchpoints on each deal on which it had a comparison, so that
/// their errors can be taken over the deals.
pub fn matchpoints(tricks: &[Vec<Vec<Option<usize>>>]) -> Vec<(Vec<f64>, Vec<f64>)> {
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
                let (mut d, mut dn, mut f, mut fn_) = (0.0, 0, 0.0, 0);
                for fixed in 0..n {
                    for other in (0..n).filter(|&o| o != e) {
                        if let (Some(mine), Some(theirs)) = (t[e][fixed], t[other][fixed]) {
                            d += beat(mine, theirs);
                            dn += 1;
                        }
                        // The defence does better when the declarer takes fewer.
                        if let (Some(mine), Some(theirs)) = (t[fixed][e], t[fixed][other]) {
                            f += beat(theirs, mine);
                            fn_ += 1;
                        }
                    }
                }
                if dn > 0 {
                    declaring.push(d / dn as f64);
                }
                if fn_ > 0 {
                    defending.push(f / fn_ as f64);
                }
            }
            (declaring, defending)
        })
        .collect()
}

/// A hand as text, by suits from spades down, as in `SAK3 H- DQJT92 C8765`.
pub fn hand_text(cards: Cards) -> String {
    [bridge_deck::Suit::Spades, bridge_deck::Suit::Hearts, bridge_deck::Suit::Diamonds, bridge_deck::Suit::Clubs]
        .iter()
        .map(|&suit| {
            let ranks: String = cards.in_suit(suit).rev().map(|c| c.rankchar()).collect();
            format!("{}{}", suit.latin(), if ranks.is_empty() { "-".to_string() } else { ranks })
        })
        .collect::<Vec<_>>()
        .join(" ")
}

/// A call as text: `P`, `X`, `XX`, `1C` to `7S`, or `1NT` to `7NT`.
pub fn call_text(bid: Bid) -> String {
    match bid {
        Bid::Pass => "P".to_string(),
        Bid::Double => "X".to_string(),
        Bid::Redouble => "XX".to_string(),
        Bid::NT(l) => format!("{l}NT"),
        Bid::Suit(l, s) => format!("{l}{}", s.latin()),
    }
}

/// A card as text, such as `SA` or `HT`.
pub fn card_text(card: Card) -> String {
    format!("{}{}", card.suit().latin(), card.rankchar())
}

/// A card read from text, with its suit first or last, as in `SA`, `as`,
/// `♠A`, `10H` or `H10`; or `None`.
pub fn parse_card(text: &str) -> Option<Card> {
    let text: String = text.trim().to_uppercase().replace("10", "T").chars().filter(|c| !c.is_whitespace()).collect();
    let suits = ['S', 'H', 'D', 'C', '♠', '♥', '♦', '♣'];
    let ordered = match text.chars().next()? {
        c if suits.contains(&c) => text.clone(),
        _ => {
            let last = text.chars().last()?;
            format!("{last}{}", &text[..text.len() - last.len_utf8()])
        }
    };
    let cards: Cards = ordered.parse().ok()?;
    (cards.len() == 1).then(|| cards.clone().next()).flatten()
}

/// The seat that won a trick, from its leader and its cards in order.
fn winner(leader: Seat, cards: &[Card; 4], trump: Option<bridge_deck::Suit>) -> Seat {
    let mut best = 0;
    for (k, card) in cards.iter().enumerate().skip(1) {
        let b = cards[best];
        let beats = if card.suit() == b.suit() { card.rank() > b.rank() } else { Some(card.suit()) == trump };
        if beats {
            best = k;
        }
    }
    leader + best
}

/// The game as the player whose turn it is sees it, as text for a person
/// (or a Claude) to play from: the auction, the contract, the hands in sight,
/// the tricks so far and the trick being played.
pub fn render(game: &GameState<()>) -> String {
    use std::fmt::Write;
    let mut out = String::new();
    let viewer = game.turn().unwrap();
    let declarer = game.find_declarer().unwrap();
    let dummy = declarer + 2;
    let playing = game.hand_playing().unwrap();
    let led = !game.played.is_empty() || !game.tricks.is_empty();
    let trump = match game.highest_contract_bid() {
        Some(Bid::Suit(_, suit)) => Some(suit),
        _ => None,
    };
    let name = |s: Seat| format!("{s:?}");
    let hand = hand_text;
    let role = if viewer == declarer {
        "declarer".to_string()
    } else if viewer == declarer + 1 {
        "defender on declarer's left".to_string()
    } else {
        "defender on declarer's right".to_string()
    };
    writeln!(out, "You are {} ({role}). Contract: {}.", name(viewer), contract(game)).unwrap();
    let calls: Vec<String> = game
        .bids
        .iter()
        .enumerate()
        .map(|(k, b)| {
            format!("{}:{}", &name(game.dealer + k)[..1], call_text(*b))
        })
        .collect();
    writeln!(out, "Auction (dealer {}): {}", name(game.dealer), calls.join(" ")).unwrap();
    writeln!(out, "Tricks: declarer's side {}, defenders {}.", declarer_tricks(game), game.tricks.len() - declarer_tricks(game)).unwrap();
    writeln!(out, "Your hand ({}): {}", name(viewer), hand(game.hands[viewer])).unwrap();
    if viewer == declarer || (led && viewer != dummy) {
        writeln!(out, "Dummy ({}): {}", name(dummy), hand(game.hands[dummy])).unwrap();
    }
    for (k, (leader, cards)) in game.tricks.iter().enumerate() {
        let shown: Vec<String> = cards.iter().enumerate().map(|(i, &c)| format!("{}:{}", &name(*leader + i)[..1], card_text(c))).collect();
        writeln!(out, "Trick {}: {} won by {}", k + 1, shown.join(" "), name(winner(*leader, cards, trump))).unwrap();
    }
    let current: Vec<String> = if game.played.len() == 4 { Vec::new() } else { game.played.iter().enumerate().map(|(i, &c)| format!("{}:{}", &name(game.lead.unwrap() + i)[..1], card_text(c))).collect() };
    writeln!(out, "Trick {} so far: {}", game.tricks.len() + 1, if current.is_empty() { "(to lead)".to_string() } else { current.join(" ") }).unwrap();
    let legal: Vec<String> = game.could_be_played().map(card_text).collect();
    writeln!(out, "Play from {}{}. Legal: {}", name(playing), if playing == viewer { "" } else { " (dummy)" }, legal.join(" ")).unwrap();
    out
}

/// The game as the player whose turn it is sees it, as JSON for a page to
/// draw: what [`render`] writes, with the cards as `SA`, `HT` and so on.
pub fn view(game: &GameState<()>) -> serde_json::Value {
    use serde_json::json;
    let viewer = game.turn().unwrap();
    let declarer = game.find_declarer().unwrap();
    let dummy = declarer + 2;
    let led = !game.played.is_empty() || !game.tricks.is_empty();
    let trump = match game.highest_contract_bid() {
        Some(Bid::Suit(_, suit)) => Some(suit),
        _ => None,
    };
    let name = |s: Seat| format!("{s:?}");
    let cards = |c: Cards| c.rev().map(card_text).collect::<Vec<_>>();
    let role = if viewer == declarer {
        "declarer"
    } else if viewer == declarer + 1 {
        "left"
    } else {
        "right"
    };
    let mut hands = serde_json::Map::new();
    hands.insert(name(viewer), json!(cards(game.hands[viewer])));
    if viewer == declarer || (led && viewer != dummy) {
        hands.insert(name(dummy), json!(cards(game.hands[dummy])));
    }
    let tricks: Vec<_> = game
        .tricks
        .iter()
        .map(|(leader, played)| {
            json!({
                "leader": name(*leader),
                "cards": played.iter().map(|&c| card_text(c)).collect::<Vec<_>>(),
                "winner": name(winner(*leader, played, trump)),
            })
        })
        .collect();
    let current: Vec<String> = if game.played.len() == 4 { Vec::new() } else { game.played.iter().map(|&c| card_text(c)).collect() };
    json!({
        "viewer": name(viewer),
        "role": role,
        "declarer": name(declarer),
        "dummy": name(dummy),
        "dealer": name(game.dealer),
        "contract": contract(game),
        "auction": game.bids.iter().map(|&b| call_text(b)).collect::<Vec<_>>(),
        "declarer_tricks": declarer_tricks(game),
        "defence_tricks": game.tricks.len() - declarer_tricks(game),
        "hands": hands,
        "tricks": tricks,
        "lead": game.lead.map(name),
        "current": current,
        "playing": name(game.hand_playing().unwrap()),
        "legal": game.could_be_played().map(card_text).collect::<Vec<_>>(),
    })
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
        let t = vec![vec![vec![Some(10), Some(10)], vec![Some(9), Some(9)]]];
        let scores = matchpoints(&t);
        assert_eq!(scores[0].0, vec![1.0]);
        assert_eq!(scores[1].0, vec![0.0]);
        assert_eq!(scores[0].1, vec![0.5]);
        assert_eq!(scores[1].1, vec![0.5]);
    }
}
