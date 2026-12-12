//! Beliefs about where the cards that a player cannot see lie (see
//! `robot/MODELS.md`, "Card locations"): a distribution over the ways that
//! the unseen cards can be split between the two hidden hands, the first
//! and the second after the player, as the play model's `FirstLength` and
//! `SecondLength` have them.
//!
//! With x<sub>c</sub> = 1 when card c is in the first hidden hand, and
//! L<sub>s</sub> and H that hand's length in suit s and its high card
//! points,
//!
//!   P(x) ∝ exp(Σ<sub>c</sub> h<sub>c</sub>x<sub>c</sub> +
//!   Σ<sub>s</sub> φ<sub>s</sub>(L<sub>s</sub>) + ψ(H)),
//!
//! over the splits that give the first hand the number of cards that it
//! holds and that agree with the cards whose place is known (the suits a
//! hand has shown out of).  It is the maximum-entropy distribution with
//! given chances for each card, each suit's length and the points, so those
//! cannot contradict each other, and with every parameter 0 it is vacant
//! places.  Each suit's sum over its own splits is a polynomial in two
//! variables, one counting the first hand's cards and one its points, and
//! the product of the four gives the normalization, the chances and exact
//! deals.

use bridge_deck::{Card, Cards, Suit};
use rand::Rng;

/// The most cards, and one more than the most points, that a hand can hold.
const COUNTS: usize = 14;
const POINTS: usize = 41;

/// The parameters are kept within this, beyond which a card's place is
/// certain to within e<sup>-30</sup> anyway, so that no sum overflows.
const MOST: f64 = 30.0;

/// The number of `card` among the 52.
pub(crate) fn index(card: Card) -> usize {
    card.suit() as usize * 13 + card.rank() as usize - 2
}

/// The high card points of `card`.
fn points(card: Card) -> usize {
    card.rank().saturating_sub(10) as usize
}

/// The parameters of a [`Beliefs`], or a slope of the log likelihood in
/// them: a field for each card, a potential for each suit and length of the
/// first hidden hand, and one for its points.
#[derive(Clone, Debug, PartialEq)]
pub(crate) struct Parameters {
    pub(crate) h: [f64; 52],
    pub(crate) phi: [[f64; COUNTS]; 4],
    pub(crate) psi: [f64; POINTS],
}

impl Default for Parameters {
    fn default() -> Self {
        Parameters {
            h: [0.0; 52],
            phi: [[0.0; COUNTS]; 4],
            psi: [0.0; POINTS],
        }
    }
}

/// A distribution over the splits of the unseen cards between the two
/// hidden hands.
#[derive(Clone, Debug)]
pub(crate) struct Beliefs {
    /// The cards of the two hidden hands.
    pub(crate) unseen: Cards,
    /// Those known to be in the first, and in the second.
    pub(crate) in_first: Cards,
    pub(crate) in_second: Cards,
    /// How many cards the first holds.
    pub(crate) first_size: usize,
    pub(crate) parameters: Parameters,
    /// Whether the first hand's points are counted, for ψ; without them
    /// every card counts as no points and the sums are far quicker.
    pub(crate) points: bool,
    /// What an opening lead showed, if anything (see [`Block`]).
    pub(crate) block: Option<Block>,
}

/// The chance that the beliefs give, when an opening lead is made, to its
/// breaking the conventions: the splits that break them together have this
/// chance then, and what is played later moves it as it moves any chance.
/// The robots always keep the conventions, and this keeps a lead that does
/// not from leaving no split at all.
pub(crate) const LEAD_MISS: f64 = 1e-3;

/// A potential on how many cards of a rank block the first hand holds: the
/// cards of one suit above the card that opened the play, of which the lead
/// shows how many the leader held (see `opening_lead::lead_facts`).  It
/// weighs a split by e<sup>potential[m]</sup>, `m` being how many of the
/// block's unseen cards the first hand holds (those known to be there with
/// them): 0 for the count the lead shows, and for the others one value that
/// gives them together the chance [`LEAD_MISS`] when the lead is made.  The block is the highest cards of
/// its suit, which come first in the order that a suit's cards are summed
/// over ([`Beliefs::chain`]), so that the count of the cards summed over
/// so far, once they are summed over, is the count in the block.
#[derive(Clone, Debug, PartialEq)]
pub(crate) struct Block {
    pub(crate) cards: Cards,
    pub(crate) potential: [f64; COUNTS],
}

/// The chances that a [`Beliefs`] gives.
#[derive(Clone, Debug)]
pub(crate) struct Chances {
    /// Of each card being in the first hidden hand (0 for a card that is not
    /// unseen).
    pub(crate) card: [f64; 52],
    /// Of the first hand holding each number of cards of each suit.
    pub(crate) length: [[f64; COUNTS]; 4],
    /// Of the first hand holding each number of high card points.
    pub(crate) points: [f64; POINTS],
    /// The log of the normalization.
    pub(crate) log_normalization: f64,
}

/// A suit's free cards with their weights and points, the forward weights
/// of each, the suit's context, and the backward weights of each once they
/// are wanted.
type SuitWeights = (
    Vec<(Card, f64, usize)>,
    Vec<Poly>,
    Poly,
    std::sync::OnceLock<Vec<Poly>>,
);

/// The joint chances of where some cards of a suit lie (see
/// [`Beliefs::joint`]).
pub(crate) struct Joint {
    beliefs: Beliefs,
    suits: [SuitWeights; 4],
    log_z: f64,
}

impl Joint {
    /// The chances of each way that `cards`, free cards of one suit with no
    /// other free card of the suit between them, lie: for each number below
    /// 2<sup>n</sup>, whose bit `t` says whether card `t` is in the first
    /// hidden hand.
    pub(crate) fn of(&self, cards: &[Card]) -> Vec<f64> {
        let Some(&lowest) = cards.first() else {
            return vec![1.0];
        };
        let suit = lowest.suit();
        let (free, forward, context, backward) = &self.suits[suit as usize];
        let backward = backward.get_or_init(|| self.beliefs.backward(suit, forward, context));
        let n = cards.len();
        // The suit's cards are summed over from the highest down (see
        // `Beliefs::chain`), so the cards come there in the reverse order,
        // and bit `t` is for the card at `n - 1 - t` of them.
        let highest = cards[n - 1];
        let start = free
            .iter()
            .position(|f| f.0 == highest)
            .expect("a free card");
        assert!(
            cards
                .iter()
                .rev()
                .enumerate()
                .all(|(t, &c)| free.get(start + t).is_some_and(|f| f.0 == c)),
            "cards that are free and next to each other"
        );
        // Where the cards straddle the end of a block, its weight goes in
        // here, by the count of the first hand's cards in it.
        let block = self
            .beliefs
            .block_of(suit)
            .filter(|(b, _)| start < *b && *b < start + n);
        let (before, after) = (&forward[start], &backward[start + n]);
        (0..1usize << n)
            .map(|bits| {
                let (mut w, mut k_more, mut p_more, mut in_block) = (1.0, 0, 0, 0);
                for (t, &(_, weight, points)) in free[start..start + n].iter().enumerate() {
                    if bits & (1 << (n - 1 - t)) != 0 {
                        w *= weight;
                        k_more += 1;
                        p_more += points;
                        if block.as_ref().is_some_and(|(b, _)| start + t < *b) {
                            in_block += 1;
                        }
                    }
                }
                let mut sum = 0.0;
                for k in 0..before.counts {
                    let weight = block
                        .as_ref()
                        .map_or(1.0, |(_, weight)| weight(k + in_block));
                    if weight == 0.0 {
                        continue;
                    }
                    for p in 0..before.points {
                        sum += weight * before.get(k, p) * after.get(k + k_more, p + p_more);
                    }
                }
                if sum > 0.0 {
                    (before.log_scale + after.log_scale + (w * sum).ln() - self.log_z).exp()
                } else {
                    0.0
                }
            })
            .collect()
    }
}

/// Weights by the first hand's cards and points, `counts` by `points` of
/// them (any beyond have none), each times e<sup>`log_scale`</sup>.
#[derive(Clone)]
struct Poly {
    log_scale: f64,
    counts: usize,
    points: usize,
    c: Vec<f64>,
}

impl Poly {
    fn one() -> Poly {
        Poly {
            log_scale: 0.0,
            counts: 1,
            points: 1,
            c: vec![1.0],
        }
    }

    fn zero(counts: usize, points: usize, log_scale: f64) -> Poly {
        let (counts, points) = (counts.min(COUNTS), points.min(POINTS));
        Poly {
            log_scale,
            counts,
            points,
            c: vec![0.0; counts * points],
        }
    }

    /// The weight of `k` cards and `p` points.
    fn get(&self, k: usize, p: usize) -> f64 {
        if k < self.counts && p < self.points {
            self.c[k * self.points + p]
        } else {
            0.0
        }
    }

    fn at(&mut self, k: usize, p: usize) -> &mut f64 {
        &mut self.c[k * self.points + p]
    }

    /// The same weights with the largest made 1.
    fn normalized(mut self) -> Poly {
        let most = self.c.iter().copied().fold(0.0, f64::max);
        if most > 0.0 {
            self.c.iter_mut().for_each(|w| *w /= most);
            self.log_scale += most.ln();
        }
        self
    }

    /// The weights of two sets of cards together.
    fn times(&self, other: &Poly) -> Poly {
        let mut product = Poly::zero(
            self.counts + other.counts - 1,
            self.points + other.points - 1,
            self.log_scale + other.log_scale,
        );
        for k in 0..self.counts {
            for p in 0..self.points {
                let w = self.get(k, p);
                if w == 0.0 {
                    continue;
                }
                for l in 0..other.counts.min(product.counts - k) {
                    let row = &other.c[l * other.points..][..other.points.min(product.points - p)];
                    let start = (k + l) * product.points + p;
                    for (o, &v) in product.c[start..start + row.len()].iter_mut().zip(row) {
                        *o += w * v;
                    }
                }
            }
        }
        product.normalized()
    }

    /// The weights with one more card that weighs `w` and has `points`, or
    /// without it.
    fn with_card(&self, w: f64, points: usize) -> Poly {
        let mut next = Poly::zero(self.counts + 1, self.points + points, self.log_scale);
        for k in 0..self.counts {
            for p in 0..self.points {
                let v = self.get(k, p);
                *next.at(k, p) += v;
                if k + 1 < next.counts && p + points < next.points {
                    *next.at(k + 1, p + points) += v * w;
                }
            }
        }
        next.normalized()
    }

    /// The log of the sum of the weights times those of `other`.
    fn log_dot(&self, other: &Poly) -> f64 {
        let mut sum = 0.0;
        for k in 0..self.counts {
            for p in 0..self.points {
                sum += self.get(k, p) * other.get(k, p);
            }
        }
        self.log_scale + other.log_scale + sum.ln()
    }
}

/// The log of the sum of e<sup>x</sup> over `xs`.
fn log_sum_exp(xs: impl Iterator<Item = f64>) -> f64 {
    let xs: Vec<f64> = xs.collect();
    let most = xs.iter().copied().fold(f64::NEG_INFINITY, f64::max);
    if most == f64::NEG_INFINITY {
        return most;
    }
    most + xs.iter().map(|x| (x - most).exp()).sum::<f64>().ln()
}

impl Beliefs {
    /// Vacant places: every split of the `unseen` cards that gives the first
    /// hand `first_size` of them equally likely.
    pub(crate) fn vacant(unseen: Cards, first_size: usize) -> Beliefs {
        Beliefs {
            unseen,
            in_first: Cards::EMPTY,
            in_second: Cards::EMPTY,
            first_size,
            parameters: Parameters::default(),
            points: true,
            block: None,
        }
    }

    /// The free cards of `suit` in the order that they are summed over: the
    /// highest first, so that a [`Block`] comes first.
    fn chain(&self, suit: Suit) -> Vec<Card> {
        let mut cards: Vec<Card> = self.free().in_suit(suit).collect();
        cards.reverse();
        cards
    }

    /// For `suit`, how many of its free cards are in the block, which are the
    /// first of [`Beliefs::chain`], and the block's weight of each count of
    /// the first hand's cards among those (with the block's cards known to be
    /// in the first hand): `None` when the suit has no block.
    fn block_of(&self, suit: Suit) -> Option<(usize, impl Fn(usize) -> f64 + '_)> {
        let block = self
            .block
            .as_ref()
            .filter(|b| b.cards.in_suit(suit) == b.cards && !b.cards.is_empty())?;
        let free = (self.free() & block.cards).len();
        let known = (self.in_first & block.cards).len();
        Some((free, move |k: usize| {
            block.potential.get(k + known).map_or(0.0, |&v| v.exp())
        }))
    }

    /// The high card points of `card`, or 0 if the beliefs leave points out.
    fn points_of(&self, card: Card) -> usize {
        if self.points {
            points(card)
        } else {
            0
        }
    }

    /// The high card points of `cards`, or 0 if the beliefs leave points out.
    fn points_in(&self, cards: Cards) -> usize {
        cards.map(|card| self.points_of(card)).sum()
    }

    /// The unseen cards whose place is not known.
    fn free(&self) -> Cards {
        self.unseen - self.in_first - self.in_second
    }

    /// How many of the free cards the first hand holds.
    fn wanted(&self) -> usize {
        self.first_size - self.in_first.len()
    }

    fn h(&self, card: Card) -> f64 {
        self.parameters.h[index(card)].clamp(-MOST, MOST)
    }

    fn phi(&self, suit: Suit, length: usize) -> f64 {
        self.parameters.phi[suit as usize][length].clamp(-MOST, MOST)
    }

    fn psi(&self, points: usize) -> f64 {
        self.parameters.psi[points].clamp(-MOST, MOST)
    }

    /// The weights of the free cards of `suit`, one more card at a time:
    /// after none, the first, and so on, by how many the first hand holds
    /// and their points.
    fn forward(&self, suit: Suit) -> Vec<Poly> {
        let block = self.block_of(suit);
        let weigh = |forward: &mut Vec<Poly>| {
            if let Some((b, weight)) = &block {
                if forward.len() == b + 1 {
                    let last = forward.last_mut().unwrap();
                    for k in 0..last.counts {
                        let w = weight(k);
                        for p in 0..last.points {
                            *last.at(k, p) *= w;
                        }
                    }
                    *last = last.clone().normalized();
                }
            }
        };
        let mut forward = vec![Poly::one()];
        weigh(&mut forward);
        for card in self.chain(suit) {
            let next =
                forward[forward.len() - 1].with_card(self.h(card).exp(), self.points_of(card));
            forward.push(next);
            weigh(&mut forward);
        }
        forward
    }

    /// The weights of all the free cards of `suit` that the first hand could
    /// hold (the last of `forward`), with the length and points of those
    /// known to be there, and the suit's potential.
    fn suit(&self, suit: Suit, all: &Poly) -> Poly {
        let known = self.in_first.in_suit(suit);
        let (known_length, known_points) = (known.len(), self.points_in(known));
        let mut poly = Poly::zero(all.counts, all.points + known_points, all.log_scale);
        for k in 0..all.counts.min(COUNTS - known_length) {
            let potential = self.phi(suit, k + known_length).exp();
            for p in 0..all.points.min(POINTS - known_points) {
                *poly.at(k, p + known_points) = all.get(k, p) * potential;
            }
        }
        poly.normalized()
    }

    /// Each suit's forward weights and its weights.
    fn suits(&self) -> [(Vec<Poly>, Poly); 4] {
        Suit::ALL.map(|suit| {
            let forward = self.forward(suit);
            let poly = self.suit(suit, &forward[forward.len() - 1]);
            (forward, poly)
        })
    }

    /// The weights of the suits other than one, `others`, summed with the
    /// points potential, by how many of the free cards and how many points
    /// that suit gives the first hand, for those of `shape`: so that the
    /// suit's weights times this, summed, give the normalization.
    fn context(&self, others: &Poly, exp_psi: &[f64; POINTS], shape: &Poly) -> Poly {
        let wanted = self.wanted();
        let mut context = Poly::zero(shape.counts, shape.points, others.log_scale);
        for k in 0..context.counts.min(wanted + 1) {
            if wanted - k >= others.counts {
                continue;
            }
            let row = &others.c[(wanted - k) * others.points..][..others.points];
            for p in 0..context.points {
                *context.at(k, p) = row.iter().zip(&exp_psi[p..]).map(|(a, b)| a * b).sum();
            }
        }
        context
    }

    /// e<sup>ψ</sup> of each number of points.
    fn exp_psi(&self) -> [f64; POINTS] {
        std::array::from_fn(|p| self.psi(p).exp())
    }

    /// For each suit, the product of the weights of the other suits.
    fn others(suits: &[Poly; 4]) -> [Poly; 4] {
        let mut before = vec![Poly::one()];
        for poly in &suits[..3] {
            before.push(before[before.len() - 1].times(poly));
        }
        let mut after = vec![Poly::one()];
        for poly in suits[1..].iter().rev() {
            after.push(after[after.len() - 1].times(poly));
        }
        std::array::from_fn(|s| before[s].times(&after[3 - s]))
    }

    /// The chance of each free card of `suit` being in the first hand, from
    /// the suit's `forward` weights, its `context` and the log of the
    /// normalization: by the weights of the subsets of the cards before each
    /// card (forward) and of those after it with the context (backward), so
    /// that a card's chance is the sum over both of the splits that give it
    /// to the first.
    fn card_chances(
        &self,
        suit: Suit,
        forward: &[Poly],
        backward: &[Poly],
        log_z: f64,
    ) -> Vec<(Card, f64)> {
        let cards = self.chain(suit);
        (0..cards.len())
            .map(|i| {
                let (before, after) = (&forward[i], &backward[i + 1]);
                let (w, pts) = (self.h(cards[i]).exp(), self.points_of(cards[i]));
                let mut sum = 0.0;
                for k in 0..before.counts {
                    for p in 0..before.points {
                        sum += before.get(k, p) * after.get(k + 1, p + pts);
                    }
                }
                let chance = if sum > 0.0 {
                    (before.log_scale + after.log_scale + (w * sum).ln() - log_z).exp()
                } else {
                    0.0
                };
                (cards[i], chance)
            })
            .collect()
    }

    /// The backward weights of the free cards of `suit`: for each, those of
    /// the cards from it on with the suit's `context`, for the counts and
    /// points that the `forward` weights before it reach.
    fn backward(&self, suit: Suit, forward: &[Poly], context: &Poly) -> Vec<Poly> {
        let cards = self.chain(suit);
        let block = self.block_of(suit);
        // The block's weight, at the end of the block, by the count of the
        // first hand's cards that come before it.
        let weigh = |poly: Poly, i: usize| match &block {
            Some((b, weight)) if i == *b => {
                let mut poly = poly;
                for k in 0..poly.counts {
                    let w = weight(k);
                    for p in 0..poly.points {
                        *poly.at(k, p) *= w;
                    }
                }
                poly.normalized()
            }
            _ => poly,
        };
        let m = cards.len();
        let known = self.in_first.in_suit(suit);
        let (known_length, known_points) = (known.len(), self.points_in(known));
        // The backward weights after the last card, for the counts and
        // points that the forward weights reach.
        let last = &forward[m];
        let mut top = Poly::zero(last.counts, last.points, context.log_scale);
        for k in 0..top.counts.min(COUNTS - known_length) {
            let potential = self.phi(suit, k + known_length).exp();
            for p in 0..top.points {
                *top.at(k, p) = potential * context.get(k, p + known_points);
            }
        }
        let mut backward = vec![weigh(top.normalized(), m)];
        for i in (0..m).rev() {
            let after = &backward[backward.len() - 1];
            let (w, pts) = (self.h(cards[i]).exp(), self.points_of(cards[i]));
            let shape = &forward[i];
            let mut next = Poly::zero(shape.counts, shape.points, after.log_scale);
            for k in 0..next.counts {
                for p in 0..next.points {
                    *next.at(k, p) = after.get(k, p) + w * after.get(k + 1, p + pts);
                }
            }
            backward.push(weigh(next.normalized(), i));
        }
        backward.reverse();
        backward
    }

    /// The log of the normalization: the sum of the weights of every split.
    pub(crate) fn log_normalization(&self) -> f64 {
        self.log_normalization_of(&self.suits().map(|s| s.1))
    }

    /// The log of the normalization from the weights of each suit.
    fn log_normalization_of(&self, suits: &[Poly; 4]) -> f64 {
        let others = suits[1..]
            .iter()
            .fold(Poly::one(), |product, poly| product.times(poly));
        suits[0].log_dot(&self.context(&others, &self.exp_psi(), &suits[0]))
    }

    /// The chances of each card's place, each suit's length and the points
    /// of the first hand.
    pub(crate) fn chances(&self) -> Chances {
        let both = self.suits();
        let suits: [Poly; 4] = std::array::from_fn(|s| both[s].1.clone());
        let exp_psi = self.exp_psi();
        let others = Beliefs::others(&suits);
        let contexts: [Poly; 4] =
            std::array::from_fn(|s| self.context(&others[s], &exp_psi, &suits[s]));
        let log_z = suits[0].log_dot(&contexts[0]);
        let mut card = [0.0; 52];
        for c in self.in_first {
            card[index(c)] = 1.0;
        }
        for suit in Suit::ALL {
            let s = suit as usize;
            let backward = self.backward(suit, &both[s].0, &contexts[s]);
            for (c, chance) in self.card_chances(suit, &both[s].0, &backward, log_z) {
                card[index(c)] = chance;
            }
        }
        let mut length = [[0.0; COUNTS]; 4];
        for suit in Suit::ALL {
            let s = suit as usize;
            let known = self.in_first.in_suit(suit).len();
            for k in 0..suits[s].counts.min(COUNTS - known) {
                let sum: f64 = (0..suits[s].points)
                    .map(|p| suits[s].get(k, p) * contexts[s].get(k, p))
                    .sum();
                if sum > 0.0 {
                    length[s][k + known] =
                        (suits[s].log_scale + contexts[s].log_scale + sum.ln() - log_z).exp();
                }
            }
        }
        let all = others[0].times(&suits[0]);
        let mut points = [0.0; POINTS];
        for (p, chance) in points.iter_mut().enumerate() {
            let w = all.get(self.wanted(), p);
            if w > 0.0 {
                *chance = (all.log_scale + w.ln() + self.psi(p) - log_z).exp();
            }
        }
        Chances {
            card,
            length,
            points,
            log_normalization: log_z,
        }
    }

    /// What [`Joint::of`] needs: each suit's free cards with their forward
    /// and backward weights.
    pub(crate) fn joint(&self) -> Joint {
        let both = self.suits();
        let suits: [Poly; 4] = std::array::from_fn(|s| both[s].1.clone());
        let exp_psi = self.exp_psi();
        let others = Beliefs::others(&suits);
        let contexts: [Poly; 4] =
            std::array::from_fn(|s| self.context(&others[s], &exp_psi, &suits[s]));
        let log_z = suits[0].log_dot(&contexts[0]);
        let [a, b, c, d] = both;
        let [ca, cb, cc, cd] = contexts;
        let each = |s: usize, (forward, _): (Vec<Poly>, Poly), context: Poly| {
            let suit = Suit::ALL[s];
            let cards: Vec<(Card, f64, usize)> = self
                .chain(suit)
                .into_iter()
                .map(|card| (card, self.h(card).exp(), self.points_of(card)))
                .collect();
            (cards, forward, context, std::sync::OnceLock::new())
        };
        Joint {
            beliefs: self.clone(),
            suits: [
                each(0, a, ca),
                each(1, b, cb),
                each(2, c, cc),
                each(3, d, cd),
            ],
            log_z,
        }
    }

    /// The log of the sum of the weights of the splits that give the first
    /// hand every unseen card of `to_first` and the second every one of
    /// `to_second`, or −∞ if there are none.
    ///
    /// The weights of each suit are `suits`, and `rest` keeps, for each set
    /// of suits that no forced card is in, the weights of those suits
    /// together.
    fn log_normalization_forcing(
        &self,
        to_first: Cards,
        to_second: Cards,
        suits: &[Poly; 4],
        rest: &mut Vec<(usize, Poly)>,
    ) -> f64 {
        let (to_first, to_second) = (to_first & self.unseen, to_second & self.unseen);
        if !(to_first & to_second).is_empty()
            || !(to_first & self.in_second).is_empty()
            || !(to_second & self.in_first).is_empty()
        {
            return f64::NEG_INFINITY;
        }
        let mut forced = self.clone();
        forced.in_first += to_first;
        forced.in_second += to_second;
        if forced.in_first.len() > forced.first_size
            || forced.in_second.len() > forced.unseen.len() - forced.first_size
        {
            return f64::NEG_INFINITY;
        }
        // Cards known to be in the first hand carry no field, so those that
        // were free bring theirs.
        let fields: f64 = (to_first - self.in_first).map(|card| self.h(card)).sum();
        // Only the suits of the cards that were forced weigh otherwise.
        let touched = Suit::ALL
            .iter()
            .filter(|&&suit| !(to_first + to_second).in_suit(suit).is_empty());
        let mask = touched
            .clone()
            .fold(0, |mask, &suit| mask | 1 << suit as usize);
        let part = touched.fold(Poly::one(), |part, &suit| {
            let forward = forced.forward(suit);
            part.times(&forced.suit(suit, &forward[forward.len() - 1]))
        });
        let others = match rest.iter().find(|(m, _)| *m == mask) {
            Some((_, others)) => others.clone(),
            None => {
                let others = (0..4)
                    .filter(|s| mask & 1 << s == 0)
                    .fold(Poly::one(), |product, s| product.times(&suits[s]));
                rest.push((mask, others.clone()));
                others
            }
        };
        part.log_dot(&forced.context(&others, &forced.exp_psi(), &part)) + fields
    }

    /// The chances of how each hidden hand could beat a trick: for the first
    /// hand's state and then the second's, each 0 (it cannot), 1 (it holds a
    /// card of `led`, the unseen cards of the suit led, that is among
    /// `following`, the cards of that suit that beat the trick) or 2 (it holds
    /// no card of the suit led, and one of `ruffing`, the trumps that beat
    /// the trick, when trumps are not led).  A hand that is not `after` the
    /// player in the trick is given state 0 whatever it holds.  They are
    /// exact: each state is made of events of the form "the hand holds none
    /// of these cards", which is the other hand holding them all, and the
    /// chance of every set of those is a sum over the splits that give them
    /// to the other hand, from which inclusion–exclusion gives the chance of
    /// each way the events can fall.
    pub(crate) fn beating(
        &self,
        led: Cards,
        following: Cards,
        ruffing: Cards,
        after: [bool; 2],
    ) -> [[f64; 3]; 3] {
        self.beater().beating(led, following, ruffing, after)
    }

    /// What [`Beater::beating`] works from, for these beliefs.
    pub(crate) fn beater(&self) -> Beater {
        let suits = self.suits().map(|s| s.1);
        let log_z = self.log_normalization_of(&suits);
        Beater {
            beliefs: self.clone(),
            suits,
            log_z,
            rest: Default::default(),
            kept: Default::default(),
        }
    }
}

/// The chances of how the hidden hands could beat a trick (see
/// [`Beliefs::beating`]), worked out from weights of the suits and the
/// normalization worked out once, and keeping what it works out.
pub(crate) struct Beater {
    beliefs: Beliefs,
    suits: [Poly; 4],
    log_z: f64,
    /// For each set of suits, the weights of the others together.
    rest: std::sync::Mutex<Vec<(usize, Poly)>>,
    /// The chances worked out so far, by what they were asked for.
    kept: std::sync::Mutex<Vec<Kept>>,
}

/// The chances that a [`Beater`] has worked out, by the cards led,
/// following and ruffing and the hands after.
type Kept = ((Cards, Cards, Cards, [bool; 2]), [[f64; 3]; 3]);

impl Beater {
    /// [`Beliefs::beating`].
    pub(crate) fn beating(
        &self,
        led: Cards,
        following: Cards,
        ruffing: Cards,
        after: [bool; 2],
    ) -> [[f64; 3]; 3] {
        let key = (led, following, ruffing, after);
        if let Some((_, chances)) = self.kept.lock().unwrap().iter().find(|(k, _)| *k == key) {
            return *chances;
        }
        // The events: that hand `hand` holds none of `cards`.
        let mut events: Vec<(Cards, usize)> = Vec::with_capacity(6);
        for (hand, &later) in after.iter().enumerate() {
            if later {
                events.extend([(following, hand), (led, hand), (ruffing, hand)]);
            }
        }
        let chances = self.beating_of(&events);
        self.kept.lock().unwrap().push((key, chances));
        chances
    }

    /// The chances of the states, from the `events` of the hands after the
    /// player.
    fn beating_of(&self, events: &[(Cards, usize)]) -> [[f64; 3]; 3] {
        let beliefs = &self.beliefs;
        let (suits, log_z) = (&self.suits, self.log_z);
        let mut rest = self.rest.lock().unwrap();
        let n = events.len();
        // The chance of each set of events all happening.
        type Forced = ((Cards, Cards), f64);
        let mut known: Vec<Forced> = Vec::new();
        let all: Vec<f64> = (0..1usize << n)
            .map(|set| {
                let (mut to_first, mut to_second) = (Cards::EMPTY, Cards::EMPTY);
                for (e, &(cards, hand)) in events.iter().enumerate() {
                    if set & (1 << e) != 0 {
                        if hand == 0 {
                            to_second += cards;
                        } else {
                            to_first += cards;
                        }
                    }
                }
                let key = (to_first & beliefs.unseen, to_second & beliefs.unseen);
                if let Some(&(_, chance)) = known.iter().find(|(k, _)| *k == key) {
                    return chance;
                }
                let chance = (beliefs
                    .log_normalization_forcing(to_first, to_second, suits, &mut rest)
                    - log_z)
                    .exp();
                known.push((key, chance));
                chance
            })
            .collect();
        let mut chances = [[0.0; 3]; 3];
        for exactly in 0..1usize << n {
            // The chance of exactly these events happening, and no others.
            let mut chance = 0.0;
            for (set, &p) in all.iter().enumerate() {
                if set & exactly == exactly {
                    let sign = if (set ^ exactly).count_ones() % 2 == 0 {
                        1.0
                    } else {
                        -1.0
                    };
                    chance += sign * p;
                }
            }
            let mut states = [0; 2];
            for (hand, state) in states.iter_mut().enumerate() {
                let Some(start) = events.iter().position(|&(_, h)| h == hand) else {
                    continue;
                };
                let happened = |what: usize| exactly & (1 << (start + what)) != 0;
                *state = if !happened(0) {
                    1
                } else if happened(1) && !happened(2) {
                    2
                } else {
                    0
                };
            }
            chances[states[0]][states[1]] += chance;
        }
        // What rounding leaves below 0.
        chances.iter_mut().flatten().for_each(|c| *c = c.max(0.0));
        chances
    }
}

impl Beliefs {
    /// The log of the weight of the split that gives the first hand the
    /// unseen cards `first`, before normalization.
    fn log_weight(&self, first: Cards) -> f64 {
        assert!(
            first.difference(self.unseen).is_empty()
                && self.in_first.difference(first).is_empty()
                && (first & self.in_second).is_empty()
                && first.len() == self.first_size,
            "{first} is not a first hand of these beliefs"
        );
        let fields: f64 = (first - self.in_first).map(|card| self.h(card)).sum();
        let potentials: f64 = Suit::ALL
            .map(|suit| self.phi(suit, first.in_suit(suit).len()))
            .iter()
            .sum();
        let block = self
            .block
            .as_ref()
            .map_or(0.0, |b| b.potential[(first & b.cards).len()]);
        fields + potentials + self.psi(self.points_in(first)) + block
    }

    /// The log of the chance of the split that gives the first hand the
    /// unseen cards `first`.
    pub(crate) fn log_likelihood(&self, first: Cards) -> f64 {
        self.log_weight(first) - self.log_normalization()
    }

    /// The slope of [`Beliefs::log_likelihood`] of `first` in the
    /// parameters: what the split shows less what the beliefs expect, which
    /// is 0 for the cards whose place is known.
    pub(crate) fn slope(&self, first: Cards) -> Parameters {
        let chances = self.chances();
        let mut slope = Parameters::default();
        for card in self.free() {
            slope.h[index(card)] =
                f64::from(u8::from(first.contains(card))) - chances.card[index(card)];
        }
        for suit in Suit::ALL {
            let s = suit as usize;
            for (l, chance) in chances.length[s].iter().enumerate() {
                slope.phi[s][l] = -chance;
            }
            slope.phi[s][first.in_suit(suit).len()] += 1.0;
        }
        for (p, chance) in chances.points.iter().enumerate() {
            slope.psi[p] = -chance;
        }
        slope.psi[self.points_in(first)] += 1.0;
        slope
    }

    /// A first hand dealt from the beliefs, exactly: each suit's length and
    /// points in turn, given those of the suits before it, and then its
    /// cards given those.
    pub(crate) fn deal(&self, rng: &mut impl Rng) -> Cards {
        let suits = self.suits().map(|s| s.1);
        let mut first = self.in_first;
        let mut left = self.wanted();
        let mut so_far = 0;
        for suit in Suit::ALL {
            let s = suit as usize;
            let later = suits[s + 1..]
                .iter()
                .fold(Poly::one(), |product, poly| product.times(poly));
            // The weight of each count and points of this suit, with all
            // that the later suits can add to them.
            let mut weights = Vec::new();
            for k in 0..=left.min(suits[s].counts - 1) {
                for p in 0..suits[s].points.min(POINTS - so_far) {
                    let w = suits[s].get(k, p);
                    if w == 0.0 {
                        continue;
                    }
                    let rest = log_sum_exp(
                        (0..POINTS - so_far - p)
                            .filter(|&q| later.get(left - k, q) > 0.0)
                            .map(|q| later.get(left - k, q).ln() + self.psi(so_far + p + q)),
                    );
                    if rest > f64::NEG_INFINITY {
                        weights.push(((k, p), w.ln() + rest));
                    }
                }
            }
            let log_sum = log_sum_exp(weights.iter().map(|w| w.1));
            let mut draw = rng.gen_range(0.0..1.0);
            let mut pick = weights[weights.len() - 1].0;
            for &(choice, log_w) in &weights {
                let chance = (log_w - log_sum).exp();
                if draw < chance {
                    pick = choice;
                    break;
                }
                draw -= chance;
            }
            let (k, p) = pick;
            first += self.deal_in_suit(
                suit,
                k,
                p - self.points_in(self.in_first.in_suit(suit)),
                rng,
            );
            left -= k;
            so_far += p;
        }
        first
    }

    /// `count` of the free cards of `suit` with `points` among them, dealt
    /// with chances in proportion to e<sup>Σh</sup>.
    fn deal_in_suit(
        &self,
        suit: Suit,
        count: usize,
        points_wanted: usize,
        rng: &mut impl Rng,
    ) -> Cards {
        let cards = self.chain(suit);
        let block = self.block_of(suit);
        // The log weights of the subsets of the cards from `i` on, by their
        // number and points, with the block's weight at the end of the block,
        // where `count` less the number still to deal is the count in it.
        let n = cards.len();
        let mut rest = vec![[[f64::NEG_INFINITY; POINTS]; COUNTS]; n + 1];
        rest[n][0][0] = 0.0;
        let weigh = |rest: &mut [[f64; POINTS]; COUNTS]| {
            if let Some((_, weight)) = &block {
                for (k, row) in rest.iter_mut().enumerate() {
                    let w = if k <= count {
                        weight(count - k).ln()
                    } else {
                        f64::NEG_INFINITY
                    };
                    row.iter_mut().for_each(|v| *v += w);
                }
            }
        };
        if block.as_ref().is_some_and(|(b, _)| *b == n) {
            weigh(&mut rest[n]);
        }
        for i in (0..n).rev() {
            for k in 0..COUNTS {
                for p in 0..POINTS {
                    let without = rest[i + 1][k][p];
                    let with = if k > 0 && p >= self.points_of(cards[i]) {
                        rest[i + 1][k - 1][p - self.points_of(cards[i])] + self.h(cards[i])
                    } else {
                        f64::NEG_INFINITY
                    };
                    rest[i][k][p] = log_sum_exp([without, with].into_iter());
                }
            }
            if block.as_ref().is_some_and(|(b, _)| *b == i) {
                weigh(&mut rest[i]);
            }
        }
        let (mut k, mut p) = (count, points_wanted);
        let mut dealt = Cards::EMPTY;
        for i in 0..n {
            if k == 0 {
                break;
            }
            let with = if p >= self.points_of(cards[i]) {
                rest[i + 1][k - 1][p - self.points_of(cards[i])] + self.h(cards[i])
            } else {
                f64::NEG_INFINITY
            };
            if rng.gen_range(0.0..1.0) < (with - rest[i][k][p]).exp() {
                dealt += Cards::singleton(cards[i]);
                k -= 1;
                p -= self.points_of(cards[i]);
            }
        }
        dealt
    }
}

/// The sizes of what the evidence of a play is indexed by: who played it
/// (the declarer, a defender, or the declarer from the dummy, whose play a
/// defender sees as evidence of the declarer's hand), its place in the trick, how (a lead, a card
/// that follows suit, a ruff or a discard), the trumps (none, the card's
/// suit, another), the state of the trick before it (the player's side
/// winning or nobody yet, the card beating the winner, or losing to it),
/// and the card's rank among the unplayed cards of its suit (how many are
/// higher, up to 4).
const PLAYERS: usize = 3;
const PLACES: usize = 4;
const HOWS: usize = 4;
const TRUMPS: usize = 3;
const STATES: usize = 3;
const RANKS: usize = 5;
const CONTEXTS: usize = PLAYERS * PLACES * HOWS * TRUMPS * STATES * RANKS;
/// And for each unseen card of the suit, its rank among the unplayed cards
/// once the card is played, and how it lies to the card played: just below
/// it with nothing unplayed between (an equal), below it and below the card
/// that was winning (or with none), below it and above the card that was
/// winning (a cheaper winner), just above it, or further above.
const RELATIONS: usize = 5;
const FIELD_WEIGHTS: usize = CONTEXTS * RANKS * RELATIONS;
const LENGTH_WEIGHTS: usize = CONTEXTS * COUNTS;

/// What a play shows of the hidden hand that made it, or, for a defender, of
/// the declarer's hand when the declarer plays from the dummy: a field for
/// each unseen card of the suit played, as log odds of the card being in
/// that hand, and a potential for each length of that suit in that hand, both from one
/// table entry for each situation (see [`CONTEXTS`] and [`RELATIONS`]), all
/// in one vector of weights, the fields first.
#[derive(Clone)]
pub(crate) struct Evidence {
    pub(crate) weights: Vec<f64>,
}

impl Evidence {
    /// No evidence: vacant places, with the cards' places kept exactly.
    pub(crate) fn none() -> Evidence {
        Evidence {
            weights: vec![0.0; FIELD_WEIGHTS + LENGTH_WEIGHTS],
        }
    }

    /// The evidence of `weights`, as [`Evidence::weights`] holds them, or as
    /// they were held before the dummy's plays were evidence, which then
    /// show nothing.
    pub(crate) fn from_weights(weights: &[f64]) -> Evidence {
        let mut evidence = Evidence::none();
        if weights.len() == evidence.weights.len() {
            evidence.weights.copy_from_slice(weights);
        } else {
            // The players were the outermost index, and there were two.
            let (fields, lengths) = (FIELD_WEIGHTS / PLAYERS * 2, LENGTH_WEIGHTS / PLAYERS * 2);
            assert_eq!(weights.len(), fields + lengths, "the evidence's weights");
            evidence.weights[..fields].copy_from_slice(&weights[..fields]);
            evidence.weights[FIELD_WEIGHTS..FIELD_WEIGHTS + lengths]
                .copy_from_slice(&weights[fields..]);
        }
        evidence
    }

    /// The same evidence with the dummy's plays showing nothing.
    pub(crate) fn without_the_dummy(&self) -> Evidence {
        let mut evidence = self.clone();
        let (fields, lengths) = (FIELD_WEIGHTS / PLAYERS, LENGTH_WEIGHTS / PLAYERS);
        evidence.weights[2 * fields..FIELD_WEIGHTS].fill(0.0);
        evidence.weights[FIELD_WEIGHTS + 2 * lengths..].fill(0.0);
        evidence
    }
}

/// The prior's tables: for each hidden hand's role (the declarer or a
/// defender) and the fewest and most cards of a suit that its calls showed
/// (by the bidding system's tables, see `Convention::shown_bounds`), a
/// potential for each length it could hold, inside those bounds or not;
/// and the same for its high card points.
/// The hidden hands' roles: the declarer, or a defender.
const ROLES: usize = 2;
const LENGTH_PRIOR: usize = ROLES * COUNTS * COUNTS * COUNTS;
const POINTS_PRIOR: usize = ROLES * POINTS * POINTS * POINTS;

/// What the auction shows of the hidden hands before the opening lead, as
/// potentials on each hand's lengths and points that depend only on what
/// the calls showed, never on the calls themselves.
#[derive(Clone)]
pub(crate) struct Prior {
    pub(crate) weights: Vec<f64>,
}

impl Prior {
    /// No prior: vacant places.
    pub(crate) fn none() -> Prior {
        Prior {
            weights: vec![0.0; LENGTH_PRIOR + POINTS_PRIOR],
        }
    }

    /// The auction alone: each length and number of points outside what
    /// the calls showed costs `penalty`, and those inside are equally
    /// likely.
    pub(crate) fn walls(penalty: f64) -> Prior {
        let mut prior = Prior::none();
        for role in 0..ROLES {
            for low in 0..COUNTS {
                for high in low..COUNTS {
                    for v in (0..low).chain(high + 1..COUNTS) {
                        prior.weights[length_entry(role, low, high, v)] = -penalty;
                    }
                }
            }
            for low in 0..POINTS {
                for high in low..POINTS {
                    for v in (0..low).chain(high + 1..POINTS) {
                        prior.weights[points_entry(role, low, high, v)] = -penalty;
                    }
                }
            }
        }
        prior
    }
}

fn length_entry(role: usize, low: usize, high: usize, length: usize) -> usize {
    ((role * COUNTS + low) * COUNTS + high) * COUNTS + length
}

fn points_entry(role: usize, low: usize, high: usize, points: usize) -> usize {
    LENGTH_PRIOR + ((role * POINTS + low) * POINTS + high) * POINTS + points
}

/// What the calls of a hidden hand showed: its role, the fewest and most
/// cards of each suit, and the fewest and most points.
#[derive(Clone, Copy, Debug)]
struct Showed {
    role: usize,
    lengths: [(usize, usize); 4],
    points: (usize, usize),
}

impl Showed {
    /// Whether `hand` is outside what the calls showed.
    fn outside(&self, hand: Cards) -> bool {
        let out = |(low, high): (usize, usize), v: usize| v < low || v > high;
        Suit::ALL
            .iter()
            .any(|&suit| out(self.lengths[suit as usize], hand.in_suit(suit).len()))
            || out(self.points, hand.high_card_points())
    }
}

/// The entries of the prior that a [`Tracker`]'s beliefs started from.
#[derive(Clone)]
pub(crate) struct Opening {
    showed: [Showed; 2],
    /// The unseen cards of each suit, and their points.
    unseen: [usize; 4],
    points: usize,
}

impl Opening {
    /// The slope of the log likelihood of `beliefs`, the beliefs before the
    /// opening lead, giving the first hand `first`, in the weights of the
    /// prior, added to `slope`.
    pub(crate) fn add_slope(&self, beliefs: &Beliefs, first: Cards, slope: &mut [f64]) {
        let of_parameters = beliefs.slope(first);
        let [one, two] = self.showed;
        for suit in 0..4 {
            let n = self.unseen[suit];
            let (l1, h1) = one.lengths[suit];
            let (l2, h2) = two.lengths[suit];
            for (l, &s) in of_parameters.phi[suit].iter().enumerate().take(n + 1) {
                slope[length_entry(one.role, l1, h1, l)] += s;
                slope[length_entry(two.role, l2, h2, n - l)] += s;
            }
        }
        let ((l1, h1), (l2, h2)) = (one.points, two.points);
        for (p, &s) in of_parameters
            .psi
            .iter()
            .enumerate()
            .take(self.points.min(POINTS - 1) + 1)
        {
            slope[points_entry(one.role, l1, h1, p)] += s;
            if self.points - p < POINTS {
                slope[points_entry(two.role, l2, h2, self.points - p)] += s;
            }
        }
    }

    /// Whether either hidden hand, `first` and the rest of the unseen
    /// cards, is outside what its calls showed.
    pub(crate) fn outside(&self, first: Cards, second: Cards) -> bool {
        self.showed[0].outside(first) || self.showed[1].outside(second)
    }
}

/// The beliefs of `viewer` in `game` after `plays`, the cards played from
/// the opening lead on, from the `prior` and with the `evidence`: played
/// again from the deal, so that they depend only on what `viewer` has seen.
/// Each thread keeps, for each deal and viewer, the beliefs after each play
/// of the plays it was last asked about, and goes on from the longest start
/// that those share with `plays`, as the views of one game and of the
/// playouts from it do.
pub(crate) fn replayed<C>(
    game: &crate::GameState<C>,
    convention: &super::Convention,
    viewer: crate::Seat,
    plays: impl Iterator<Item = Card>,
    prior: &Prior,
    evidence: &Evidence,
) -> Option<Tracker> {
    use std::hash::{Hash, Hasher};
    /// The plays, and the beliefs before the first and after each.
    type Path = (Vec<Card>, Vec<Tracker>);
    thread_local! {
        static PATHS: std::cell::RefCell<std::collections::HashMap<u64, Path>> = Default::default();
    }
    let plays: Vec<Card> = plays.collect();
    let mut hasher = std::collections::hash_map::DefaultHasher::new();
    game.original_hands
        .iter()
        .for_each(|hand| hand.to_string().hash(&mut hasher));
    (
        viewer as usize,
        game.dealer as usize,
        game.known_bids().len(),
    )
        .hash(&mut hasher);
    (
        std::ptr::from_ref(prior) as usize,
        std::ptr::from_ref(evidence) as usize,
    )
        .hash(&mut hasher);
    let key = hasher.finish();
    game.dummy()?;
    let mut replay = game.without_connections();
    replay.rewind_play();
    PATHS.with(|paths| {
        let mut paths = paths.borrow_mut();
        if paths.len() > 256 {
            paths.clear();
        }
        let path = match paths.entry(key) {
            std::collections::hash_map::Entry::Occupied(entry) => entry.into_mut(),
            std::collections::hash_map::Entry::Vacant(entry) => {
                let mut tracker = Tracker::new(&replay, viewer)?;
                tracker.start(&replay, convention, prior);
                entry.insert((Vec::new(), vec![tracker]))
            }
        };
        let shared = path
            .0
            .iter()
            .zip(&plays)
            .take_while(|(a, b)| a == b)
            .count();
        path.0.truncate(shared);
        path.1.truncate(shared + 1);
        for &card in &plays[..shared] {
            replay.play(card);
        }
        for &card in &plays[shared..] {
            let mut tracker = path.1[path.1.len() - 1].clone();
            tracker.observe(&replay, card, evidence);
            replay.play(card);
            path.0.push(card);
            path.1.push(tracker);
        }
        Some(path.1[path.1.len() - 1].clone())
    })
}

/// The entries of the evidence that one play added to a [`Tracker`]'s
/// beliefs, for the slope of later log likelihoods in them.
#[derive(Clone)]
pub(crate) struct Update {
    /// Each unseen card of the suit, with its entry.
    fields: Vec<(Card, usize)>,
    /// The entry for the length 0 of the suit in the hand that played.
    lengths: usize,
    suit: Suit,
    /// Whether the play showed something of the first hidden hand.
    first: bool,
    /// The unseen cards of the suit, after the play.
    unseen: usize,
}

impl Update {
    /// The slope of the log likelihood of `beliefs`, those just after this
    /// update, giving the first hand `first`, in the weights of the
    /// evidence, added to `slope`.
    pub(crate) fn add_slope(&self, beliefs: &Beliefs, first: Cards, slope: &mut [f64]) {
        let of_parameters = beliefs.slope(first);
        let sign = if self.first { 1.0 } else { -1.0 };
        for &(card, entry) in &self.fields {
            slope[entry] += sign * of_parameters.h[index(card)];
        }
        let phi = &of_parameters.phi[self.suit as usize];
        for (l, &s) in phi.iter().enumerate().take(self.unseen + 1) {
            let entry = if self.first {
                self.lengths + l
            } else {
                self.lengths + self.unseen - l
            };
            slope[entry] += s;
        }
    }
}

/// Whether `card`, played after `winning`, beats it.
fn beats(trump: Option<Suit>, card: Card, winning: Card) -> bool {
    if card.suit() == winning.suit() {
        card.rank() > winning.rank()
    } else {
        Some(card.suit()) == trump
    }
}

/// What a player who remembers the play believes about the two hands that it
/// cannot see, kept from the opening lead to the end: the declarer about
/// the defenders, and each defender about partner and the declarer.
#[derive(Clone)]
pub(crate) struct Tracker {
    /// The two hidden hands, the first after the player first.
    pub(crate) first: crate::Seat,
    pub(crate) second: crate::Seat,
    declarer: crate::Seat,
    pub(crate) beliefs: Beliefs,
}

impl Tracker {
    /// The beliefs of `viewer`, the declarer or a defender, before the
    /// opening lead of `game`, with the dummy in sight: vacant places.
    pub(crate) fn new<C>(game: &crate::GameState<C>, viewer: crate::Seat) -> Option<Tracker> {
        let dummy = game.dummy()?;
        if viewer == dummy {
            return None;
        }
        let mut hidden = (1..4).map(|n| viewer + n).filter(|&s| s != dummy);
        let (first, second) = (hidden.next()?, hidden.next()?);
        let unseen = Cards::ALL - game.original_hands[viewer] - game.original_hands[dummy];
        Some(Tracker {
            first,
            second,
            declarer: dummy + 2,
            beliefs: Beliefs::vacant(unseen, 13),
        })
    }

    /// Adds to the beliefs, before the opening lead of `game`, what the
    /// `prior` makes of what the calls of each hidden hand showed, read by
    /// `convention`: the first hand's lengths and points directly, and the
    /// second's as what the first's leave it.  Gives the entries it used.
    pub(crate) fn start<C>(
        &mut self,
        game: &crate::GameState<C>,
        convention: &super::Convention,
        prior: &Prior,
    ) -> Opening {
        let showed = [self.first, self.second].map(|seat| {
            let caller = game.hand_called_by(seat);
            let place = (caller as usize + 4 - game.dealer as usize) % 4;
            let bids = game.known_bids();
            let offset = (bids.len() + 4 - place) % 4;
            let (min, max) = convention.shown_bounds(bids, offset);
            let bounds = |low: u8, high: u8, most: usize| {
                let low = (low as usize).min(most);
                (low, (high as usize).clamp(low, most))
            };
            Showed {
                role: usize::from(seat != self.declarer),
                lengths: Suit::ALL
                    .map(|suit| bounds(min.length[suit], max.length[suit], COUNTS - 1)),
                points: bounds(min.hcp, max.hcp, POINTS - 1),
            }
        });
        let unseen = Suit::ALL.map(|suit| self.beliefs.unseen.in_suit(suit).len());
        let points = self.beliefs.points_in(self.beliefs.unseen);
        let opening = Opening {
            showed,
            unseen,
            points,
        };
        let [one, two] = showed;
        let parameters = &mut self.beliefs.parameters;
        for (suit, &n) in unseen.iter().enumerate() {
            let (l1, h1) = one.lengths[suit];
            let (l2, h2) = two.lengths[suit];
            for (l, potential) in parameters.phi[suit].iter_mut().enumerate().take(n + 1) {
                *potential += prior.weights[length_entry(one.role, l1, h1, l)]
                    + prior.weights[length_entry(two.role, l2, h2, n - l)];
            }
        }
        let ((l1, h1), (l2, h2)) = (one.points, two.points);
        for (p, potential) in parameters
            .psi
            .iter_mut()
            .enumerate()
            .take(points.min(POINTS - 1) + 1)
        {
            *potential += prior.weights[points_entry(one.role, l1, h1, p)];
            if points - p < POINTS {
                *potential += prior.weights[points_entry(two.role, l2, h2, points - p)];
            }
        }
        opening
    }

    /// Takes in the play of `card` next in `game`, as `game` is before it:
    /// the card leaves the unseen cards, a hand that does not follow suit
    /// has shown out, and the play of a hidden hand, or for a defender the
    /// declarer's play from the dummy, adds the `evidence` of how it was
    /// played, which it gives as an [`Update`].
    pub(crate) fn observe<C>(
        &mut self,
        game: &crate::GameState<C>,
        card: Card,
        evidence: &Evidence,
    ) -> Option<Update> {
        let seat = game.hand_playing()?;
        let dummy = self.declarer + 2;
        // The hidden hand that the play shows something of, and who played.
        let (shown, player) = if seat == self.first || seat == self.second {
            (seat, usize::from(seat != self.declarer))
        } else if seat == dummy && (self.declarer == self.first || self.declarer == self.second) {
            (self.declarer, 2)
        } else {
            return None;
        };
        let first = shown == self.first;
        let trick: &[Card] = if game.played.len() == 4 {
            &[]
        } else {
            &game.played
        };
        let trump = game.trump();
        let unplayed = game
            .hands
            .iter()
            .fold(Cards::EMPTY, |all, &hand| all + hand);
        let suit = card.suit();
        let led = trick.first().map(|c| c.suit());
        let how = match led {
            None => 0,
            Some(led) if led == suit => 1,
            Some(_) if Some(suit) == trump => 2,
            Some(_) => 3,
        };
        let trumps = match trump {
            None => 0,
            Some(t) if t == suit => 1,
            Some(_) => 2,
        };
        let leader = game.lead?;
        let mut winner = 0;
        for (i, &c) in trick.iter().enumerate().skip(1) {
            if beats(trump, c, trick[winner]) {
                winner = i;
            }
        }
        let winning = trick.get(winner).copied();
        let state = match winning {
            None => 0,
            Some(_) if leader + winner == seat + 2 => 0,
            Some(w) if beats(trump, card, w) => 1,
            Some(_) => 2,
        };
        let rank_among = |c: Card, cards: Cards| {
            cards
                .in_suit(c.suit())
                .filter(|x| x.rank() > c.rank())
                .count()
                .min(RANKS - 1)
        };
        let context = ((((player * PLACES + trick.len()) * HOWS + how) * TRUMPS + trumps) * STATES
            + state)
            * RANKS
            + rank_among(card, unplayed);

        // What is known exactly, which the dummy's cards were already.
        let beliefs = &mut self.beliefs;
        let gone = Cards::singleton(card);
        if seat != dummy {
            beliefs.unseen -= gone;
            beliefs.in_first -= gone;
            beliefs.in_second -= gone;
        }
        let parameters = &mut beliefs.parameters;
        if seat != dummy && first {
            // The first hand now holds one card fewer of the suit and fewer
            // points, so each potential moves to the length and points it
            // now stands for.
            beliefs.first_size -= 1;
            let phi = &mut parameters.phi[suit as usize];
            phi.rotate_left(1);
            phi[COUNTS - 1] = 0.0;
            let p = if beliefs.points { points(card) } else { 0 };
            parameters.psi.rotate_left(p);
            parameters.psi[POINTS - p..].fill(0.0);
            // And it holds one card fewer of a block that the card is in.
            if let Some(block) = beliefs.block.as_mut().filter(|b| b.cards.contains(card)) {
                block.potential.rotate_left(1);
            }
        }
        parameters.h[index(card)] = 0.0;
        if let Some(led) = led.filter(|&led| led != suit && seat != dummy) {
            let rest = beliefs.unseen.in_suit(led) - beliefs.in_first - beliefs.in_second;
            if first {
                beliefs.in_second += rest;
            } else {
                beliefs.in_first += rest;
            }
        }

        // What an opening lead shows by the conventions, exactly, in place of
        // what the evidence would make of it.
        // (`PLAY_LOC_NO_LEAD_FACTS` leaves them out, to see what they are worth.)
        if game.tricks.is_empty()
            && game.played.is_empty()
            && seat != dummy
            && std::env::var_os("PLAY_LOC_NO_LEAD_FACTS").is_none()
        {
            let mut led = game.without_connections();
            led.play(card);
            if let Some(fact) = super::opening_lead::lead_facts(&led) {
                let held = match fact.shows {
                    super::opening_lead::LeadShows::FourthBest => 3,
                    super::opening_lead::LeadShows::Highest => 0,
                };
                let cards = Cards::higher_than(card);
                // The leader's cards of the block are all unseen, since the
                // player sees the others; the first hand holds them, or the
                // rest of the unseen ones.
                let first_holds = if first {
                    Some(held)
                } else {
                    (beliefs.unseen & cards).len().checked_sub(held)
                };
                // The splits that keep the conventions, and those that do not,
                // which together have the chance LEAD_MISS.
                let with = |keep: bool| {
                    let potential = std::array::from_fn(|m| {
                        if (Some(m) == first_holds) == keep {
                            0.0
                        } else {
                            f64::NEG_INFINITY
                        }
                    });
                    let mut weighed = beliefs.clone();
                    weighed.block = Some(Block { cards, potential });
                    weighed.log_normalization()
                };
                let (kept, broken) = (with(true), with(false));
                let off = if kept == f64::NEG_INFINITY || broken == f64::NEG_INFINITY {
                    0.0
                } else {
                    (LEAD_MISS / (1.0 - LEAD_MISS)).ln() + kept - broken
                };
                let potential = std::array::from_fn(|m| {
                    if Some(m) == first_holds && kept > f64::NEG_INFINITY {
                        0.0
                    } else {
                        off
                    }
                });
                beliefs.block = Some(Block { cards, potential });
                return None;
            }
        }

        // What the way it was played shows.
        let after = unplayed - gone;
        let sign = if first { 1.0 } else { -1.0 };
        let mut fields = Vec::new();
        for c in (beliefs.unseen - beliefs.in_first - beliefs.in_second).in_suit(suit) {
            let (low, high) = if c.rank() < card.rank() {
                (c, card)
            } else {
                (card, c)
            };
            let touching = !after
                .in_suit(suit)
                .any(|x| x.rank() > low.rank() && x.rank() < high.rank());
            let relation = if c.rank() < card.rank() {
                if touching {
                    0
                } else if winning.is_some_and(|w| w.suit() == suit && c.rank() > w.rank()) {
                    2
                } else {
                    1
                }
            } else if touching {
                3
            } else {
                4
            };
            let entry = (context * RANKS + rank_among(c, after)) * RELATIONS + relation;
            beliefs.parameters.h[index(c)] += sign * evidence.weights[entry];
            fields.push((c, entry));
        }
        let lengths = FIELD_WEIGHTS + context * COUNTS;
        let unseen = beliefs.unseen.in_suit(suit).len();
        let phi = &mut beliefs.parameters.phi[suit as usize];
        for (l, potential) in phi.iter_mut().enumerate().take(unseen + 1) {
            *potential += evidence.weights[if first {
                lengths + l
            } else {
                lengths + unseen - l
            }];
        }
        Some(Update {
            fields,
            lengths,
            suit,
            first,
            unseen,
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use rand::rngs::StdRng;
    use rand::SeedableRng;

    /// Every first hand of `beliefs`, with the log of its weight.
    fn every_split(beliefs: &Beliefs) -> Vec<(Cards, f64)> {
        let free: Vec<Card> = beliefs.free().collect();
        let mut splits = Vec::new();
        for bits in 0u32..1 << free.len() {
            if bits.count_ones() as usize != beliefs.wanted() {
                continue;
            }
            let chosen = (0..free.len())
                .filter(|i| bits & (1 << i) != 0)
                .fold(Cards::EMPTY, |cards, i| cards + Cards::singleton(free[i]));
            let first = beliefs.in_first + chosen;
            splits.push((first, beliefs.log_weight(first)));
        }
        splits
    }

    /// Beliefs about a random part of a deal, with random parameters and
    /// some cards' places known.
    fn random_beliefs(rng: &mut StdRng, size: usize) -> Beliefs {
        let mut deck = Cards::ALL;
        let unseen = deck.pick_rng(rng, size).unwrap();
        let mut beliefs = Beliefs::vacant(unseen, size / 2);
        // A suit that the second hand has shown out of.
        let void = Suit::ALL[rng.gen_range(0..4)];
        let known = unseen.in_suit(void);
        if known.len() <= beliefs.first_size {
            beliefs.in_first = known;
        }
        let mut free = beliefs.free();
        if let Some(card) = free.pick_rng(rng, 1) {
            beliefs.in_second = card;
        }
        let p = &mut beliefs.parameters;
        p.h.iter_mut().for_each(|h| *h = rng.gen_range(-2.0..2.0));
        p.phi
            .iter_mut()
            .flatten()
            .for_each(|phi| *phi = rng.gen_range(-1.5..1.5));
        p.psi
            .iter_mut()
            .for_each(|psi| *psi = rng.gen_range(-1.0..1.0));
        // Half the time, a block: the cards of a suit above some rank, with
        // a potential on the first hand's count among them, soft, or hard
        // with one count that can be met.
        let suits: Vec<Suit> = Suit::ALL
            .into_iter()
            .filter(|&s| beliefs.free().in_suit(s).len() >= 2)
            .collect();
        if !suits.is_empty() && rng.gen_bool(0.5) {
            let suit = suits[rng.gen_range(0..suits.len())];
            let free: Vec<Card> = beliefs.free().in_suit(suit).collect();
            let below = free[rng.gen_range(0..free.len() - 1)];
            let cards = Cards::higher_than(below);
            let mut potential = [0.0; COUNTS];
            if rng.gen_bool(0.5) {
                potential
                    .iter_mut()
                    .for_each(|v| *v = rng.gen_range(-2.0..2.0));
            } else {
                let known = (beliefs.in_first & cards).len();
                let most = known + (beliefs.free() & cards).len().min(beliefs.wanted());
                let allowed = rng.gen_range(known..=most);
                potential
                    .iter_mut()
                    .enumerate()
                    .for_each(|(m, v)| *v = if m == allowed { 0.0 } else { f64::NEG_INFINITY });
            }
            beliefs.block = Some(Block { cards, potential });
        }
        beliefs
    }

    #[test]
    fn chances_are_those_of_every_split_counted() {
        let mut rng = StdRng::seed_from_u64(3);
        for size in [2, 7, 12, 15, 18] {
            for _ in 0..5 {
                let beliefs = random_beliefs(&mut rng, size);
                let splits = every_split(&beliefs);
                let log_z = log_sum_exp(splits.iter().map(|s| s.1));
                let chances = beliefs.chances();
                assert!(
                    (chances.log_normalization - log_z).abs() < 1e-9,
                    "{} against {log_z}",
                    chances.log_normalization
                );
                let mut card = [0.0; 52];
                let mut length = [[0.0; COUNTS]; 4];
                let mut points = [0.0; POINTS];
                for (first, log_w) in &splits {
                    let chance = (log_w - log_z).exp();
                    for c in *first {
                        card[index(c)] += chance;
                    }
                    for suit in Suit::ALL {
                        length[suit as usize][first.in_suit(suit).len()] += chance;
                    }
                    points[first.high_card_points()] += chance;
                    // A split that a hard block rules out has no weight either way.
                    if *log_w == f64::NEG_INFINITY {
                        assert_eq!(beliefs.log_likelihood(*first), f64::NEG_INFINITY);
                    } else {
                        assert!((beliefs.log_likelihood(*first) - (log_w - log_z)).abs() < 1e-9);
                    }
                }
                let close =
                    |a: &[f64], b: &[f64]| a.iter().zip(b).all(|(x, y)| (x - y).abs() < 1e-9);
                assert!(
                    close(&chances.card, &card),
                    "{:?}\n{:?}",
                    chances.card,
                    card
                );
                assert!(close(chances.length.as_flattened(), length.as_flattened()));
                assert!(close(&chances.points, &points));
            }
        }
    }

    #[test]
    fn joint_chances_are_those_of_every_split_counted() {
        let mut rng = StdRng::seed_from_u64(9);
        let mut checked = 0;
        for size in [8, 13, 17] {
            for _ in 0..4 {
                let beliefs = random_beliefs(&mut rng, size);
                let splits = every_split(&beliefs);
                let log_z = log_sum_exp(splits.iter().map(|s| s.1));
                let joint = beliefs.joint();
                for suit in Suit::ALL {
                    let free: Vec<Card> = beliefs.free().in_suit(suit).collect();
                    for n in 1..=3.min(free.len()) {
                        for start in 0..=free.len() - n {
                            let cards = &free[start..start + n];
                            let chances = joint.of(cards);
                            let mut counted = vec![0.0; 1 << n];
                            for (first, log_w) in &splits {
                                let bits = (0..n)
                                    .filter(|&t| first.contains(cards[t]))
                                    .map(|t| 1 << t)
                                    .sum::<usize>();
                                counted[bits] += (log_w - log_z).exp();
                            }
                            for (a, b) in chances.iter().zip(&counted) {
                                assert!((a - b).abs() < 1e-9, "{chances:?} against {counted:?}");
                            }
                            checked += 1;
                        }
                    }
                }
            }
        }
        assert!(checked > 50, "only {checked}");
    }

    #[test]
    fn the_slope_is_that_of_the_log_likelihood() {
        let mut rng = StdRng::seed_from_u64(4);
        let beliefs = random_beliefs(&mut rng, 16);
        let first = beliefs.deal(&mut rng);
        let slope = beliefs.slope(first);
        let e = 1e-6;
        let along = |change: &dyn Fn(&mut Parameters, f64)| {
            let mut up = beliefs.clone();
            change(&mut up.parameters, e);
            let mut down = beliefs.clone();
            change(&mut down.parameters, -e);
            (up.log_likelihood(first) - down.log_likelihood(first)) / (2.0 * e)
        };
        for card in beliefs.free() {
            let i = index(card);
            assert!((along(&|p, e| p.h[i] += e) - slope.h[i]).abs() < 1e-6);
        }
        for s in 0..4 {
            for l in 0..COUNTS {
                assert!((along(&|p, e| p.phi[s][l] += e) - slope.phi[s][l]).abs() < 1e-6);
            }
        }
        for q in 0..POINTS {
            assert!((along(&|p, e| p.psi[q] += e) - slope.psi[q]).abs() < 1e-6);
        }
    }

    #[test]
    fn deals_come_with_their_chances() {
        let mut rng = StdRng::seed_from_u64(5);
        let beliefs = random_beliefs(&mut rng, 10);
        let splits = every_split(&beliefs);
        let log_z = log_sum_exp(splits.iter().map(|s| s.1));
        let draws = 200_000;
        let mut counts = std::collections::HashMap::new();
        for _ in 0..draws {
            *counts.entry(beliefs.deal(&mut rng)).or_insert(0usize) += 1;
        }
        let mut chi_squared = 0.0;
        for (first, log_w) in &splits {
            let expected = (log_w - log_z).exp() * draws as f64;
            let seen = *counts.get(first).unwrap_or(&0) as f64;
            chi_squared += (seen - expected).powi(2) / expected;
        }
        assert_eq!(
            counts
                .keys()
                .filter(|first| !splits.iter().any(|s| s.0 == **first))
                .count(),
            0
        );
        // Far beyond what chance gives for this many splits.
        let freedom = splits.len() as f64 - 1.0;
        assert!(
            chi_squared < freedom + 6.0 * (2.0 * freedom).sqrt(),
            "chi squared {chi_squared} on {freedom}"
        );
    }

    /// Trackers for the declarer and both defenders of `game`.
    fn trackers(game: &crate::GameState<()>) -> Vec<Tracker> {
        let declarer = game.dummy().unwrap() + 2;
        [declarer, declarer + 1, declarer + 3]
            .iter()
            .map(|&viewer| Tracker::new(game, viewer).unwrap())
            .collect()
    }

    #[test]
    fn trackers_keep_the_cards_places_exactly() {
        let mut rng = StdRng::seed_from_u64(7);
        let mut evidence = Evidence::none();
        evidence
            .weights
            .iter_mut()
            .for_each(|w| *w = rng.gen_range(-1.0..1.0));
        let (mut updates, mut from_the_dummy) = (0, 0);
        for game in crate::ai::opening_lead::candidates::opening_leads(29, 20) {
            let mut game = game.without_connections();
            let mut trackers = trackers(&game);
            while !game.hand_done {
                let legal: Vec<Card> = game.could_be_played().collect();
                let card = legal[rng.gen_range(0..legal.len())];
                let before = trackers.clone();
                let observed: Vec<Option<Update>> = trackers
                    .iter_mut()
                    .map(|t| t.observe(&game, card, &evidence))
                    .collect();
                let at = game.without_connections();
                game.play(card);
                for ((tracker, update), before) in trackers.iter().zip(&observed).zip(&before) {
                    let beliefs = &tracker.beliefs;
                    let first = game.hands[tracker.first];
                    assert_eq!(beliefs.unseen, first + game.hands[tracker.second]);
                    assert!(beliefs.in_first.difference(first).is_empty());
                    assert!(beliefs
                        .in_second
                        .difference(game.hands[tracker.second])
                        .is_empty());
                    assert_eq!(beliefs.first_size, first.len());
                    let Some(update) = update else { continue };
                    if beliefs.unseen.is_empty() {
                        continue;
                    }
                    updates += 1;
                    from_the_dummy += usize::from(at.hand_playing() == at.dummy());
                    // The slope through this update alone, against a finite
                    // difference of the update with each entry moved.
                    let mut slope = vec![0.0; evidence.weights.len()];
                    update.add_slope(beliefs, first, &mut slope);
                    let used: Vec<usize> = update
                        .fields
                        .iter()
                        .map(|f| f.1)
                        .chain([update.lengths, update.lengths + 1])
                        .collect();
                    for entry in used {
                        let moved = |by: f64| {
                            let mut moved = evidence.clone();
                            moved.weights[entry] += by;
                            let mut tracker = before.clone();
                            tracker.observe(&at, card, &moved);
                            tracker.beliefs.log_likelihood(first)
                        };
                        let e = 1e-5;
                        let difference = (moved(e) - moved(-e)) / (2.0 * e);
                        assert!(
                            (difference - slope[entry]).abs() < 1e-6,
                            "entry {entry}: {difference} against {}",
                            slope[entry]
                        );
                    }
                }
            }
        }
        assert!(updates > 500, "only {updates} updates");
        assert!(
            from_the_dummy > 100,
            "only {from_the_dummy} updates from the dummy"
        );
    }

    #[test]
    fn the_prior_slope_is_that_of_the_log_likelihood() {
        let mut rng = StdRng::seed_from_u64(8);
        let mut prior = Prior::walls(3.0);
        prior
            .weights
            .iter_mut()
            .for_each(|w| *w += rng.gen_range(-0.5..0.5));
        let mut checked = 0;
        for game in crate::ai::opening_lead::candidates::opening_leads(31, 10) {
            let convention = game.system.convention();
            for tracker in trackers(&game) {
                let first = game.hands[tracker.first];
                let mut started = tracker.clone();
                let opening = started.start(&game, &convention, &prior);
                let mut slope = vec![0.0; prior.weights.len()];
                opening.add_slope(&started.beliefs, first, &mut slope);
                let used: Vec<usize> = (0..slope.len())
                    .filter(|&i| slope[i] != 0.0)
                    .take(40)
                    .collect();
                for entry in used {
                    let moved = |by: f64| {
                        let mut moved = prior.clone();
                        moved.weights[entry] += by;
                        let mut t = tracker.clone();
                        t.start(&game, &convention, &moved);
                        t.beliefs.log_likelihood(first)
                    };
                    let e = 1e-5;
                    let difference = (moved(e) - moved(-e)) / (2.0 * e);
                    assert!(
                        (difference - slope[entry]).abs() < 1e-6,
                        "entry {entry}: {difference} against {}",
                        slope[entry]
                    );
                    checked += 1;
                }
            }
        }
        assert!(checked > 500, "only {checked}");
    }

    #[test]
    fn replayed_beliefs_are_the_same_kept_or_afresh() {
        let mut rng = StdRng::seed_from_u64(13);
        let mut prior = Prior::walls(5.0);
        prior
            .weights
            .iter_mut()
            .for_each(|w| *w += rng.gen_range(-0.3..0.3));
        let mut evidence = Evidence::none();
        evidence
            .weights
            .iter_mut()
            .for_each(|w| *w = rng.gen_range(-0.5..0.5));
        let mut compared = 0;
        for game in crate::ai::opening_lead::candidates::opening_leads(43, 8) {
            let convention = game.system.convention();
            let declarer = game.dummy().unwrap() + 2;
            // Several plays of the same deal, which share their starts.
            for _ in 0..4 {
                let mut played = game.without_connections();
                let mut plays = Vec::new();
                while !played.hand_done {
                    for viewer in [declarer, declarer + 1, declarer + 3] {
                        let kept = replayed(
                            &game,
                            &convention,
                            viewer,
                            plays.iter().copied(),
                            &prior,
                            &evidence,
                        )
                        .unwrap();
                        let mut afresh = Tracker::new(&game, viewer).unwrap();
                        afresh.start(&game, &convention, &prior);
                        let mut replay = game.without_connections();
                        for &card in &plays {
                            afresh.observe(&replay, card, &evidence);
                            replay.play(card);
                        }
                        assert_eq!(kept.beliefs.unseen, afresh.beliefs.unseen);
                        assert_eq!(
                            (kept.beliefs.in_first, kept.beliefs.in_second),
                            (afresh.beliefs.in_first, afresh.beliefs.in_second)
                        );
                        assert_eq!(kept.beliefs.parameters, afresh.beliefs.parameters);
                        compared += 1;
                    }
                    let legal: Vec<Card> = played.could_be_played().collect();
                    let card = legal[rng.gen_range(0..legal.len())];
                    plays.push(card);
                    played.play(card);
                }
            }
        }
        assert!(compared > 1000, "only {compared}");
    }

    /// The cards of `cards` that `keep` keeps, asked one card at a time.
    fn some_of(cards: Cards, mut keep: impl FnMut() -> bool) -> Cards {
        cards
            .filter(|_| keep())
            .fold(Cards::EMPTY, |kept, card| kept + Cards::singleton(card))
    }

    #[test]
    fn the_chances_of_beating_are_those_of_every_split_counted() {
        let mut rng = StdRng::seed_from_u64(19);
        let mut checked = 0;
        for size in [6, 8, 10, 12] {
            for _ in 0..30 {
                let beliefs = random_beliefs(&mut rng, size);
                let suits: Vec<Suit> = Suit::ALL
                    .into_iter()
                    .filter(|&s| !beliefs.unseen.in_suit(s).is_empty())
                    .collect();
                let led_suit = suits[rng.gen_range(0..suits.len())];
                let led = beliefs.unseen.in_suit(led_suit);
                let following = some_of(led, || rng.gen_bool(0.5));
                let trumps = Suit::ALL[rng.gen_range(0..4)];
                let ruffing = if trumps == led_suit {
                    Cards::EMPTY
                } else {
                    some_of(beliefs.unseen.in_suit(trumps), || rng.gen_bool(0.6))
                };
                let after = [rng.gen_bool(0.7), rng.gen_bool(0.7)];
                let chances = beliefs.beating(led, following, ruffing, after);
                let splits = every_split(&beliefs);
                let log_z = log_sum_exp(splits.iter().map(|s| s.1));
                let state = |hand: Cards, after: bool| {
                    if !after {
                        0
                    } else if !(hand & following).is_empty() {
                        1
                    } else if (hand & led).is_empty() && !(hand & ruffing).is_empty() {
                        2
                    } else {
                        0
                    }
                };
                let mut counted = [[0.0; 3]; 3];
                for (first, log_w) in &splits {
                    let second = beliefs.unseen - *first;
                    counted[state(*first, after[0])][state(second, after[1])] +=
                        (log_w - log_z).exp();
                }
                let total: f64 = chances.iter().flatten().sum();
                assert!((total - 1.0).abs() < 1e-9, "the chances sum to {total}");
                for (a, b) in chances.iter().flatten().zip(counted.iter().flatten()) {
                    assert!((a - b).abs() < 1e-9, "{chances:?} against {counted:?}");
                }
                checked += 1;
            }
        }
        assert!(checked >= 100);
    }

    #[test]
    fn evidence_from_before_the_dummy_shows_nothing_of_the_dummy() {
        let mut rng = StdRng::seed_from_u64(17);
        let mut evidence = Evidence::none();
        evidence
            .weights
            .iter_mut()
            .for_each(|w| *w = rng.gen_range(-1.0..1.0));
        let (fields, lengths) = (FIELD_WEIGHTS / PLAYERS * 2, LENGTH_WEIGHTS / PLAYERS * 2);
        let old: Vec<f64> = evidence.weights[..fields]
            .iter()
            .chain(&evidence.weights[FIELD_WEIGHTS..FIELD_WEIGHTS + lengths])
            .copied()
            .collect();
        assert_eq!(
            Evidence::from_weights(&old).weights,
            evidence.without_the_dummy().weights
        );
        assert_eq!(
            Evidence::from_weights(&evidence.weights).weights,
            evidence.weights
        );
    }

    #[test]
    fn the_beliefs_hold_what_the_opening_lead_shows() {
        use crate::ai::opening_lead::{lead_facts, likely_opening_leads, Auction, LeadShows};
        let prior = Prior::walls(5.0);
        let (mut checked, mut fourth) = (0, 0);
        for game in crate::ai::opening_lead::candidates::opening_leads(17, 120) {
            let convention = game.system.convention();
            let mut game = game.without_connections();
            let leader = game.turn().unwrap();
            let lead = likely_opening_leads(&Auction::new(&game).unwrap(), game.hands[leader])[0];
            let mut trackers = trackers(&game);
            for tracker in &mut trackers {
                tracker.start(&game, &convention, &prior);
                tracker.observe(&game, lead, &Evidence::none());
            }
            game.play(lead);
            let Some(fact) = lead_facts(&game) else {
                continue;
            };
            let held = if fact.shows == LeadShows::FourthBest {
                3.0
            } else {
                0.0
            };
            fourth += usize::from(fact.shows == LeadShows::FourthBest);
            for tracker in trackers
                .iter()
                .filter(|t| t.first == leader || t.second == leader)
            {
                let beliefs = &tracker.beliefs;
                assert!(beliefs.block.is_some());
                let chances = beliefs.chances();
                // The leader's expected count among the cards above the lead.
                let in_first: f64 = (beliefs.unseen & Cards::higher_than(lead))
                    .map(|c| chances.card[index(c)])
                    .sum();
                let above = (beliefs.unseen & Cards::higher_than(lead)).len() as f64;
                let leaders = if tracker.first == leader {
                    in_first
                } else {
                    above - in_first
                };
                assert!(
                    (leaders - held).abs() < 0.05,
                    "{lead}: {leaders} against {held}"
                );
                assert!(
                    beliefs
                        .log_likelihood(game.hands[tracker.first])
                        .is_finite(),
                    "the true deal is possible"
                );
                checked += 1;
            }
        }
        assert!(
            checked > 20 && fourth > 0,
            "{checked} trackers, {fourth} fourth-best leads"
        );
    }

    #[test]
    fn vacant_places_gives_each_card_its_share() {
        let unseen: Cards = Cards::ALL.in_suit(Suit::Spades) + Cards::ALL.in_suit(Suit::Hearts);
        let chances = Beliefs::vacant(unseen, 13).chances();
        for card in unseen {
            assert!((chances.card[index(card)] - 0.5).abs() < 1e-12);
        }
        // A 7–6 or 6–7 split of a suit of 13 between two hands of 13 of 26.
        let six = chances.length[Suit::Spades as usize][6];
        let exact = (binomial(13, 6) * binomial(13, 7)) as f64 / binomial(26, 13) as f64;
        assert!((six - exact).abs() < 1e-12);
    }

    fn binomial(n: u64, k: u64) -> u64 {
        (0..k).fold(1, |b, i| b * (n - i) / (i + 1))
    }
}

#[cfg(test)]
mod timing {
    use super::*;
    use rand::rngs::StdRng;
    use rand::SeedableRng;

    /// How long the chances and a deal take for 26 unseen cards.
    #[test]
    #[ignore]
    fn time_the_chances() {
        let mut rng = StdRng::seed_from_u64(6);
        let mut deck = Cards::ALL;
        let mut beliefs = Beliefs::vacant(deck.pick_rng(&mut rng, 26).unwrap(), 13);
        beliefs
            .parameters
            .h
            .iter_mut()
            .for_each(|h| *h = rng.gen_range(-2.0..2.0));
        let started = std::time::Instant::now();
        let n = 200;
        let mut sum = 0.0;
        for _ in 0..n {
            sum += beliefs.chances().card.iter().sum::<f64>();
        }
        println!("chances: {:?} each ({sum})", started.elapsed() / n);
        let started = std::time::Instant::now();
        for _ in 0..n {
            sum += beliefs.log_normalization();
        }
        println!("normalization: {:?} each", started.elapsed() / n);
        let started = std::time::Instant::now();
        for _ in 0..n {
            sum += beliefs.deal(&mut rng).len() as f64;
        }
        println!("deal: {:?} each ({sum})", started.elapsed() / n);
        beliefs.points = false;
        let started = std::time::Instant::now();
        for _ in 0..n {
            sum += beliefs.chances().card.iter().sum::<f64>();
        }
        println!(
            "chances without points: {:?} each ({sum})",
            started.elapsed() / n
        );
    }
}
