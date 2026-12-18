//! A solver for deals in which every card is known.
//!
//! [`Naive`](crate::Naive) solves those too, when nothing is unknown, but it is
//! built for deals with unknown cards, whose scores are means over samples, so
//! it works out the exact score of every position it reaches.  With every card
//! known, a score is a whole number of tricks, and a question with a yes or no
//! answer, "can the side on lead take at least `target` more tricks?", is much
//! cheaper to answer: a defence that holds the leaders below the target ends
//! the search of a play, whatever else that play might lead to.  The number of
//! tricks is found by asking that question a few times, in a binary search.
//! What each answer shows of a position, a least and a most number of tricks,
//! is kept, so later questions about the same position are answered at once,
//! and so are the many positions in which the side on lead has enough top
//! cards to take the target without any search.

#[cfg(test)]
use crate::ordering::fitted::plays as plays_to_try;
use crate::{beats, winner_so_far, PositionHasher, Starting};
use bridge_deck::{Card, Cards, Suit};
use std::collections::HashMap;
use std::hash::BuildHasherDefault;

/// The plays to try for the next player to `trick`: those of
/// [`likely_plays`](crate::likely_plays), since only the tests try a fitted
/// order (see [`DoubleDummy::with_play_weights`]), which keeps it out of the
/// solver's search.
#[cfg(not(test))]
fn plays_to_try(
    trump: Option<Suit>,
    _weights: Option<&[f32]>,
    hands: &[Cards; 4],
    trick: &[Card],
) -> impl Iterator<Item = Card> {
    crate::likely_plays(trump, hands, trick)
}

/// How the cards of some `hands` are renumbered, so that the gaps that the
/// cards played before them leave are closed up, as they are after each trick
/// the solver plays.  Positions that differ only in cards gone from the deck
/// are then the same.
#[derive(Clone, Copy)]
struct Renumbering {
    hands: [Cards; 4],
    /// Every card in the `hands`.
    all: Cards,
}

impl Renumbering {
    fn new(hands: [Cards; 4]) -> Self {
        Renumbering {
            hands,
            all: hands[0] + hands[1] + hands[2] + hands[3],
        }
    }
    /// The hands, renumbered among their cards.
    fn hands(self) -> [Cards; 4] {
        self.hands.map(|hand| hand.renumbered_among(self.all))
    }
    /// A card of the hands, renumbered the same way.
    fn card(self, card: Card) -> Card {
        Cards::singleton(card)
            .renumbered_among(self.all)
            .max()
            .unwrap()
    }
}

/// The most tricks, from none to `n`, that `makes` says can be taken, where
/// `makes(target)` is true for fewer tricks whenever it is for more.  It is
/// found by bisection, or, when `guess` is near, by stepping up or down from
/// it one trick at a time.
fn most_tricks(n: usize, guess: Option<usize>, mut makes: impl FnMut(usize) -> bool) -> usize {
    match guess {
        None => {
            let (mut low, mut high) = (0, n);
            while low < high {
                let target = (low + high).div_ceil(2);
                if makes(target) {
                    low = target;
                } else {
                    high = target - 1;
                }
            }
            low
        }
        Some(guess) => {
            let mut tricks = guess.min(n);
            if makes(tricks) {
                while tricks < n && makes(tricks + 1) {
                    tricks += 1;
                }
            } else {
                tricks -= 1;
                while !makes(tricks) {
                    tricks -= 1;
                }
            }
            tricks
        }
    }
}

/// What is known of each position.
type Bounds = HashMap<Starting, Known, BuildHasherDefault<PositionHasher>>;

/// What is known of a position: the least and the most tricks that the side
/// on lead can take, and the lead that last made a target, if one has.
#[derive(Clone, Copy)]
struct Known {
    lower: u8,
    upper: u8,
    lead: Option<Card>,
}

/// A double-dummy solver: every hand is known to everyone, and everyone plays
/// as well as can be.
#[derive(Clone)]
pub struct DoubleDummy {
    trump: Option<Suit>,
    bounds: Bounds,
    /// The most positions that `bounds` keeps before it is emptied, so that
    /// a hard deal cannot use up the memory.
    limit: usize,
    /// The weights of a fitted order of plays, if it is to be used instead
    /// of the tiers of [`likely_plays`](crate::likely_plays), which only the
    /// tests try.
    #[cfg(test)]
    weights: Option<std::sync::Arc<[f32]>>,
}

impl DoubleDummy {
    /// A solver for deals played with `trump` as trumps, or in notrump.
    pub fn new(trump: Option<Suit>) -> Self {
        DoubleDummy {
            trump,
            bounds: Bounds::default(),
            limit: usize::MAX,
            #[cfg(test)]
            weights: None,
        }
    }

    /// This solver, keeping what it knows of at most `positions` positions:
    /// when it has learned that many, it forgets them all and goes on.  The
    /// table is only a cache, so this changes how long a hard deal takes and
    /// never what is found, and bounds the solver's memory to about 64 bytes
    /// a position.
    pub fn with_table_limit(mut self, positions: usize) -> Self {
        self.limit = positions;
        self
    }

    /// The weights of the fitted order of plays to try, if there are any.
    fn weights(&self) -> Option<&[f32]> {
        #[cfg(test)]
        return self.weights.as_deref();
        #[cfg(not(test))]
        None
    }

    /// This solver, trying plays in the order of the network fitted in
    /// `ordering::fitted` with `weights`, one for each of its entries.  The
    /// order changes only how long it takes, never what it finds.
    #[cfg(test)]
    pub(crate) fn with_play_weights(mut self, weights: Vec<f32>) -> Self {
        assert_eq!(weights.len(), crate::ordering::fitted::ENTRIES);
        self.weights = Some(weights.into());
        self
    }

    /// The tricks that the side on lead takes with best play by everyone,
    /// where `hands` are the hands in the order of play from the leader, all
    /// of the same size.
    pub fn tricks(&mut self, hands: [Cards; 4]) -> usize {
        self.search(hands, None)
    }

    /// [`DoubleDummy::tricks`], which is cheaper when `guess` is close to the
    /// answer.  The guess changes only how long it takes, never what it finds.
    pub fn tricks_near(&mut self, hands: [Cards; 4], guess: usize) -> usize {
        self.search(hands, Some(guess))
    }

    fn search(&mut self, hands: [Cards; 4], guess: Option<usize>) -> usize {
        let position = Starting {
            hands: Renumbering::new(hands).hands(),
            unknown: Cards::EMPTY,
        };
        position.check();
        most_tricks(hands[0].len(), guess, |target| {
            self.at_least(position, target)
        })
    }

    /// The tricks that the side that led this trick takes, with best play by
    /// everyone, after `plays` have been made to it from `hands`, which are
    /// the hands as they were before the trick.  There may be from one to
    /// four plays.
    pub fn tricks_after(&mut self, hands: [Cards; 4], plays: &[Card]) -> usize {
        let renumbering = Renumbering::new(hands);
        let plays: Vec<Card> = plays.iter().map(|&card| renumbering.card(card)).collect();
        self.search_after(renumbering.hands(), &plays, None)
    }

    /// Whether the side that led this trick takes at least `target` of the
    /// tricks that are left, with best play by everyone, after `plays` have
    /// been made to it from `hands`, which are the hands as they were before
    /// the trick.  There may be from one to four plays.
    ///
    /// This is the one question that [`DoubleDummy::tricks_after`] asks
    /// several times over, so it is several times cheaper.
    pub fn takes_at_least_after(
        &mut self,
        hands: [Cards; 4],
        plays: &[Card],
        target: usize,
    ) -> bool {
        let renumbering = Renumbering::new(hands);
        let plays: Vec<Card> = plays.iter().map(|&card| renumbering.card(card)).collect();
        self.makes_after_plays(renumbering.hands(), &plays, target)
    }

    /// Whether the side that led this trick takes at least `target` of the
    /// tricks that are left after `plays`, from `hands`, both renumbered.
    fn makes_after_plays(&mut self, hands: [Cards; 4], plays: &[Card], target: usize) -> bool {
        if target > hands[0].len() {
            return false;
        }
        let winner = winner_so_far(plays, self.trump);
        let mut trick = [plays[0]; 4];
        trick[..plays.len()].copy_from_slice(plays);
        target == 0 || self.makes_from(hands, &mut trick, plays.len(), winner, target)
    }

    /// The tricks that the side that led this trick takes, with best play by
    /// everyone after it, after each card that the next player could play to
    /// `plays`, from `hands`, which are the hands as they were before the
    /// trick.  There may be from none to three plays.
    ///
    /// This is [`DoubleDummy::tricks_after`] for each card, but cheaper: the
    /// cards that touch are worked out once, and the search for each card
    /// starts from the tricks of the card before, which are usually close.
    pub fn tricks_after_each(&mut self, hands: [Cards; 4], plays: &[Card]) -> Vec<(Card, usize)> {
        assert!(plays.len() < 4, "a trick has four cards");
        let renumbering = Renumbering::new(hands);
        let mut trick: Vec<Card> = plays.iter().map(|&card| renumbering.card(card)).collect();
        let renumbered_hands = renumbering.hands();
        // The lowest of each run of cards that touch, likeliest best first.
        let mut runs: Vec<(Card, usize)> = Vec::new();
        for card in plays_to_try(self.trump, self.weights(), &renumbered_hands, &trick) {
            trick.push(card);
            let guess = runs.last().map(|&(_, tricks)| tricks);
            runs.push((card, self.search_after(renumbered_hands, &trick, guess)));
            trick.pop();
        }
        let lowest = runs
            .iter()
            .fold(Cards::EMPTY, |cards, &(card, _)| cards.insert(card));
        let legal = match plays.first() {
            None => hands[0],
            Some(lead) => hands[plays.len()].following_suit(lead.suit()),
        };
        legal
            .map(|card| {
                // The run of a card is the one of the lowest card at or below it.
                let card_now = renumbering.card(card);
                let run = (lowest.in_suit(card.suit()) - Cards::higher_than(card_now)).max();
                let &(_, tricks) = runs.iter().find(|&&(card, _)| Some(card) == run).unwrap();
                (card, tricks)
            })
            .collect()
    }

    /// The tricks that the side that led this trick takes after `plays`, from
    /// `hands`, both renumbered, searching from `guess` if there is one.
    fn search_after(&mut self, hands: [Cards; 4], plays: &[Card], guess: Option<usize>) -> usize {
        let n = hands[0].len();
        most_tricks(n, guess, |target| {
            self.makes_after_plays(hands, plays, target)
        })
    }

    /// Whether the side on lead in `position` can take at least `target` of
    /// the tricks that are left.
    fn at_least(&mut self, position: Starting, target: usize) -> bool {
        let n = position.hands[0].len();
        if target == 0 {
            return true;
        }
        if target > n {
            return false;
        }
        // Top cards settle many questions, more cheaply than a look in the
        // table.
        if target > n - self.sure_losers(position.hands) {
            return false;
        }
        let sure = self.sure_tricks(position.hands);
        if sure >= target {
            return true;
        }
        let known = self.bounds.get(&position).copied().unwrap_or(Known {
            lower: 0,
            upper: n as u8,
            lead: None,
        });
        let (lower, upper) = (known.lower as usize, known.upper as usize);
        if target <= lower {
            return true;
        }
        if target > upper {
            return false;
        }
        // The lead that made a target before is tried first.
        let tried = known.lead;
        let leads = tried.into_iter().chain(
            plays_to_try(self.trump, self.weights(), &position.hands, &[])
                .filter(|&card| Some(card) != tried),
        );
        let mut trick = [Card::S2; 4];
        let mut lead = tried;
        let mut makes = false;
        for card in leads {
            trick[0] = card;
            if self.makes_from(position.hands, &mut trick, 1, 0, target) {
                lead = Some(card);
                makes = true;
                break;
            }
        }
        let (lower, upper) = if makes {
            (lower.max(target).max(sure), upper)
        } else {
            (lower.max(sure), upper.min(target - 1))
        };
        if self.bounds.len() >= self.limit {
            // Emptied, it keeps its allocation, so it never grows past the limit.
            self.bounds.clear();
        }
        self.bounds.insert(
            position,
            Known {
                lower: lower as u8,
                upper: upper as u8,
                lead,
            },
        );
        makes
    }

    /// Whether the side that leads this trick, from `hands` as they were
    /// before it, can take at least `target` of the tricks that are left,
    /// once the first `played` cards of `trick` have been played to it, of
    /// which the one at `winner` is winning it.
    fn makes_from(
        &mut self,
        hands: [Cards; 4],
        trick: &mut [Card; 4],
        played: usize,
        winner: usize,
        target: usize,
    ) -> bool {
        if played == 4 {
            return self.makes_after(hands, *trick, winner, target);
        }
        // The leader and their partner want the target made, and the others
        // want it not to be.
        let wants_it = played & 1 == 0;
        // Once one card settles the question, the others need not be tried,
        // so the likeliest to are tried first.
        for card in plays_to_try(self.trump, self.weights(), &hands, &trick[..played]) {
            trick[played] = card;
            let winner = if beats(card, trick[winner], self.trump) {
                played
            } else {
                winner
            };
            if self.makes_from(hands, trick, played + 1, winner, target) == wants_it {
                return wants_it;
            }
        }
        !wants_it
    }

    /// Whether the side that led the trick `plays` from `hands`, which the
    /// one at `winner` won, takes at least `target` of the tricks that were
    /// left before it.
    fn makes_after(
        &mut self,
        hands: [Cards; 4],
        plays: [Card; 4],
        winner: usize,
        target: usize,
    ) -> bool {
        let n = hands[0].len();
        let ours = winner & 1 == 0;
        if n == 1 {
            return ours as usize >= target;
        }
        // The cards are renumbered as though the ones played had never been
        // in the deck, and the winner leads to the next trick.
        let played = plays
            .iter()
            .fold(Cards::EMPTY, |cards, &card| cards.insert(card));
        let next = Starting {
            hands: [0, 1, 2, 3].map(|i| hands[(winner + i) % 4].renumbered_without(played)),
            unknown: Cards::EMPTY,
        };
        if ours {
            self.at_least(next, target - 1)
        } else {
            // The others lead next, and the leaders make their target if
            // the others take no more than the rest.
            !self.at_least(next, n - target)
        }
    }

    /// Tricks that the side not on lead takes however the leaders play: the
    /// trumps of one of them that are higher than any of the leaders'.
    fn sure_losers(&self, hands: [Cards; 4]) -> usize {
        let Some(trump) = self.trump else {
            return 0;
        };
        let theirs = (hands[1] + hands[3]).in_suit(trump);
        let above = match (hands[0] + hands[2]).in_suit(trump).max() {
            None => theirs,
            Some(best) => theirs & Cards::higher_than(best),
        };
        (hands[1] & above).len().max((hands[3] & above).len())
    }

    /// Tricks that the leader's side takes however the others play: the top
    /// cards of the leader's suits, which win while they last as long as no
    /// one else can ruff them, and then those of partner in a suit that the
    /// leader can lead to them.
    fn sure_tricks(&self, hands: [Cards; 4]) -> usize {
        let all = hands[0] + hands[1] + hands[2] + hands[3];
        // How many of the top cards of `suit` `hand` holds, from the top.
        let tops = |hand: Cards, suit: Suit| {
            let mut left = all.in_suit(suit);
            let mut tops = 0;
            while let Some(top) = left.max() {
                if !hand.contains(top) {
                    break;
                }
                tops += 1;
                left -= Cards::singleton(top);
            }
            tops
        };
        // The others can ruff the other suits unless the leader can draw
        // their trumps with top trumps first.
        let ruffing = self.trump.filter(|&trump| {
            let longest = hands[1]
                .in_suit(trump)
                .len()
                .max(hands[3].in_suit(trump).len());
            longest > 0 && tops(hands[0], trump) < longest
        });
        let mut own = 0;
        let mut partners = 0;
        // Partner's top cards in each suit that the leader can lead to them
        // and that the others cannot ruff, and none in the rest.
        let mut partner_tops = [0; 4];
        for (i, &suit) in Suit::ALL.iter().enumerate() {
            if ruffing.is_some_and(|trump| trump != suit) {
                continue;
            }
            own += tops(hands[0], suit);
            if !hands[0].in_suit(suit).is_empty() {
                partner_tops[i] = tops(hands[2], suit);
                partners = partners.max(partner_tops[i]);
            }
        }
        let n = hands[0].len();
        // The leader cashes their own winners first, and then leads to
        // partner, as long as partner has other cards to play to the leader's
        // winners than the ones that win their suit.
        let partner_can_wait = |i: usize| {
            partner_tops[i] == partners && (hands[2] - hands[2].in_suit(Suit::ALL[i])).len() >= own
        };
        let sure = if partners > 0 && (0..4).any(partner_can_wait) {
            own + partners
        } else {
            own.max(partners)
        };
        sure.min(n)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{deal, Naive};
    use rand::rngs::SmallRng;
    use rand::{Rng, SeedableRng};

    #[test]
    fn tricks_agree_with_the_naive_solver() {
        let mut rng = SmallRng::seed_from_u64(7);
        for size in 1..=7 {
            for _ in 0..100 {
                let hands = deal(&mut rng, size);
                let trump = [None, Some(Suit::Hearts), Some(Suit::Clubs)][rng.gen_range(0..3)];
                let naive = Naive::new(trump)
                    .score(Starting {
                        hands,
                        unknown: Cards::EMPTY,
                    })
                    .mean();
                let mut solver = DoubleDummy::new(trump);
                assert_eq!(naive, solver.tricks(hands) as f64, "{hands:?} {trump:?}");
                // A second question of the same solver is answered from what
                // it learnt the first time, and must agree.
                assert_eq!(naive, solver.tricks(hands) as f64);
            }
        }
    }

    fn plays_with(plays: &[Card], card: Card) -> Vec<Card> {
        let mut plays = plays.to_vec();
        plays.push(card);
        plays
    }

    #[test]
    fn tricks_after_each_card_agree_with_tricks_after_it() {
        let mut rng = SmallRng::seed_from_u64(9);
        for size in 1..=6 {
            for _ in 0..30 {
                // The hands of a deal leave gaps, as cards played before
                // them would.
                let hands = deal(&mut rng, size);
                let trump = [None, Some(Suit::Hearts)][rng.gen_range(0..2)];
                let mut plays = Vec::new();
                for seat in 0..4 {
                    let each = DoubleDummy::new(trump).tricks_after_each(hands, &plays);
                    let legal = match plays.first() {
                        None => hands[0],
                        Some(lead) => hands[seat].following_suit(lead.suit()),
                    };
                    assert_eq!(legal.len(), each.len());
                    for (card, tricks) in each {
                        assert!(legal.contains(card));
                        plays.push(card);
                        let alone = DoubleDummy::new(trump).tricks_after(hands, &plays);
                        plays.pop();
                        assert_eq!(alone, tricks, "{hands:?} {plays:?} {card:?}");
                        let mut solver = DoubleDummy::new(trump);
                        assert!(solver.takes_at_least_after(
                            hands,
                            &plays_with(&plays, card),
                            tricks
                        ));
                        assert!(!solver.takes_at_least_after(
                            hands,
                            &plays_with(&plays, card),
                            tricks + 1
                        ));
                    }
                    let mut legal = legal;
                    plays.push(legal.pick_rng(&mut rng, 1).unwrap().max().unwrap());
                }
            }
        }
    }

    #[test]
    fn tricks_after_plays_agree_with_trying_each_reply() {
        let mut rng = SmallRng::seed_from_u64(8);
        for size in 2..=5 {
            for _ in 0..30 {
                let hands = deal(&mut rng, size);
                let trump = [None, Some(Suit::Spades)][rng.gen_range(0..2)];
                let mut solver = DoubleDummy::new(trump);
                let whole = solver.tricks(hands);
                // The best lead makes as many tricks as the deal does.
                let best = hands[0]
                    .map(|lead| solver.tricks_after(hands, &[lead]))
                    .max()
                    .unwrap();
                assert_eq!(whole, best, "{hands:?}");
                for lead in hands[0] {
                    let after_lead = solver.tricks_after(hands, &[lead]);
                    // The second hand plays to hold the leaders to as few as
                    // it can.
                    let worst = hands[1]
                        .following_suit(lead.suit())
                        .map(|second| solver.tricks_after(hands, &[lead, second]))
                        .min()
                        .unwrap();
                    assert_eq!(after_lead, worst, "{hands:?} {lead:?}");
                }
            }
        }
    }

    /// How long each solver takes on deals of each size, with the sizes in
    /// `DD_SIZES` (8 to 13 by default) and `DD_DEALS` deals of each (8 by
    /// default), and `Naive` only up to 10, and how long `DoubleDummy` takes
    /// to value every lead.
    #[test]
    #[ignore]
    fn report_the_time_to_solve_a_deal() {
        let sizes: Vec<usize> = std::env::var("DD_SIZES")
            .ok()
            .map(|s| s.split(',').filter_map(|n| n.parse().ok()).collect())
            .unwrap_or((8..=13).collect());
        let deals = std::env::var("DD_DEALS")
            .ok()
            .and_then(|d| d.parse().ok())
            .unwrap_or(8);
        let time = |f: &mut dyn FnMut()| {
            let started = std::time::Instant::now();
            f();
            started.elapsed().as_secs_f64()
        };
        for size in sizes {
            let mut rng = SmallRng::seed_from_u64(size as u64);
            let mut dd = Vec::new();
            let mut leads = Vec::new();
            let mut naive = Vec::new();
            for i in 0..deals {
                let hands = deal(&mut rng, size);
                let trump = [None, Some(Suit::Spades)][i % 2];
                let mut tricks = 0;
                dd.push(time(&mut || tricks = DoubleDummy::new(trump).tricks(hands)));
                leads.push(time(&mut || {
                    let each = DoubleDummy::new(trump).tricks_after_each(hands, &[]);
                    assert_eq!(Some(tricks), each.iter().map(|&(_, tricks)| tricks).max());
                }));
                if size <= 10 {
                    let starting = Starting {
                        hands,
                        unknown: Cards::EMPTY,
                    };
                    let mut score = 0.0;
                    naive.push(time(&mut || {
                        score = Naive::new(trump).score(starting).mean()
                    }));
                    assert_eq!(tricks as f64, score);
                }
            }
            let summary = |times: &mut Vec<f64>| {
                if times.is_empty() {
                    return "-".to_string();
                }
                times.sort_by(f64::total_cmp);
                format!(
                    "mean {:.4} s, most {:.4} s",
                    times.iter().sum::<f64>() / times.len() as f64,
                    times[times.len() - 1]
                )
            };
            println!(
                "{size} cards: double dummy {}, every lead {}; naive {}",
                summary(&mut dd),
                summary(&mut leads),
                summary(&mut naive)
            );
        }
    }

    #[test]
    fn the_leader_takes_their_top_cards() {
        // In notrump, the leader holds the top three spades and the top two
        // hearts: five sure tricks.  Partner's spades and hearts are lower,
        // so add nothing.
        let hands = ["S AKQ H AK", "S 432 H 43", "S 765 H 65", "S T98 H 87"]
            .map(|hand| hand.parse::<Cards>().unwrap());
        let solver = DoubleDummy::new(None);
        assert_eq!(5, solver.sure_tricks(hands));
        // With hearts trumps, the leader's top trumps draw the others' two
        // trumps first, and then the spades are sure.
        let solver = DoubleDummy::new(Some(Suit::Hearts));
        assert_eq!(5, solver.sure_tricks(hands));
        // With a third trump to one of the others, the spades could be
        // ruffed, and only the trumps are sure.
        let hands = ["S AKQ H AK", "S 432 H 4 D 2", "S 765 H 65", "S T9 H 873"]
            .map(|hand| hand.parse::<Cards>().unwrap());
        assert_eq!(2, solver.sure_tricks(hands));
    }
}
