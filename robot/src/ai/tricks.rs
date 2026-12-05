//! A model of the tricks that any contract takes, from what one seat knows
//! during the auction: its own hand, and what the calls so far show of the
//! other three (see [`Knowledge`]).
//!
//! For a strain and a declarer (the seat itself, its partner or either
//! opponent), the chance that the declarer's side takes `k` tricks is
//!
//! ```text
//! P(k) ∝ exp(a_k + t_k s − t_k² v),   t_k = (k − 6.5) / 3.25,
//! ```
//!
//! where `s` and `v` are each a sum of one entry from each of a few tables,
//! looked up by the seat's knowledge, and the `a_k` are fourteen numbers.  It
//! is a Gaussian on the tricks in the form of an exponential family: the
//! `a_k` give the shape of the tricks of all such contracts, `s` moves their
//! mean and `v` their spread, so a hand and an auction can make the tricks
//! both more and more certain.  Its log-likelihood is concave in all of them,
//! so a fit has one best answer.  Each of the eight kinds of question (who
//! declares, and notrump or a suit) has its own `a_k`, and its own tables
//! in every shape but the shared one.
//!
//! That is the [`Form::Gaussian`].  A model of the [`Form::Tree`] instead
//! asks a [`Tree`] of yes-or-no questions, each whether the declarer's side
//! takes at least `s` tricks of those it can still take, and answers each
//! by a logistic regression on the same tables:
//!
//! ```text
//! P(at least s | between lo and hi) = 1 / (1 + exp(−b − w)),
//! ```
//!
//! where `w` is a sum of one entry from each of the question's own tables
//! and `b` is one number.  The chance of `k` tricks is the product of the
//! answers on the way to `k`.  Any 13 questions that tell the 14 counts
//! apart make a tree, from asking one count at a time from 0 up or from 13
//! down to splitting each range of counts in two; any chances of 0 to 13
//! tricks can be written with any tree, and the log-likelihood is the sum
//! of the 13 regressions', each fitted on the questions whose tricks reach
//! it, so that it too is concave and has one best answer.  Each kind of
//! question has its own tree, tables and `b` here as well, except that the
//! shared and the exact shapes' tables are the same for every kind.
//!
//! Which tables a model has is its [`Shape`]: the full shape looks at each
//! suit's holding beside what the others have shown, as a yardstick of what
//! the data allow, the small one at the few things a player counts, and the
//! shared one at those things from the declaring side's point of view, with
//! one set of tables for every kind of question, and the exact one at the
//! seat's hand and partner's exact points and trumps, the first stage of a
//! model in two.
//!
//! The second stage of that model has nothing to fit: the chances of the
//! tricks are the mean of the first stage's over partner's hands, dealt at
//! random with the other two hands that the seat cannot see and kept when
//! each fits what its calls have shown ([`Knowledge::deals`] and
//! [`TricksModel::chances_over`]).  That is the chance of a deal given the
//! seat's hand, restricted to the deals that the auction allows.

use super::opening_lead::Unseen;
use super::Convention;
use crate::{Bid, Seat};
use bridge_deck::{Card, Cards, HandValuation, Suit};
use rand::Rng;

/// What a seat knows when it is about to call: its hand, and what the calls
/// so far show of the other three hands, by its system's table.
#[derive(Clone, Debug)]
pub struct Knowledge {
    /// The seat's own hand.
    pub hand: Cards,
    /// The least and the most that the calls so far show of partner's hand,
    /// of the opponent on the left's and of the opponent on the right's.
    pub partner: (HandValuation, HandValuation),
    pub left: (HandValuation, HandValuation),
    pub right: (HandValuation, HandValuation),
    /// Who opened: 0 the seat, 1 its partner, 2 an opponent, 3 nobody yet.
    pub opener: u8,
    /// How many seats after the dealer the seat sits.
    pub position: u8,
    /// How many calls other than passes the seat and its partner have made,
    /// at most 3 each.
    pub calls: (u8, u8),
}

impl Knowledge {
    /// What `seat`, with `hand`, knows after the calls `history` from
    /// `dealer`, by what `table` says that they show.
    pub fn new(table: &Convention, dealer: Seat, history: &[Bid], seat: Seat, hand: Cards) -> Knowledge {
        let shown = |who: Seat| {
            let first = (who as usize + 4 - dealer as usize) % 4;
            table.shown_bounds(history, (history.len() + 4 - first) % 4)
        };
        let calls_by = |who: Seat| {
            history.iter().enumerate().filter(|&(i, &b)| dealer + i == who && b != Bid::Pass).count().min(3) as u8
        };
        let opener = match history.iter().position(|&b| b != Bid::Pass) {
            None => 3,
            Some(i) if dealer + i == seat => 0,
            Some(i) if dealer + i == seat + 2 => 1,
            Some(_) => 2,
        };
        Knowledge {
            hand,
            partner: shown(seat + 2),
            left: shown(seat + 1),
            right: shown(seat + 3),
            opener,
            position: ((seat as usize + 4 - dealer as usize) % 4) as u8,
            calls: (calls_by(seat), calls_by(seat + 2)),
        }
    }

    /// The least and the most points that `shown` bounds a hand to, whichever
    /// count the bounds are in: a table bounds an opening by `lhcp`, a raise
    /// by `shcp` and most else by `hcp`, and a player counts them all as
    /// points.  The least is the largest of the three least, and the most the
    /// smallest of the three most, but not below the least.
    pub fn points(shown: &(HandValuation, HandValuation)) -> (u8, u8) {
        let (least, most) = shown;
        let least = least.hcp.max(least.lhcp).max(least.shcp);
        (least, most.hcp.min(most.lhcp).min(most.shcp).max(least))
    }

    /// What [`Shape::Exact`] is told: the seat's `hand`, and partner's hand
    /// counted exactly (`partner`'s values as both bounds), of which it reads
    /// only the points and the length in trumps; nothing of the opponents.
    pub fn exact(hand: Cards, partner: Cards) -> Knowledge {
        let partner = partner.values();
        Knowledge {
            hand,
            partner: (partner, partner),
            left: (HandValuation::MIN, HandValuation::MAX),
            right: (HandValuation::MIN, HandValuation::MAX),
            opener: 3,
            position: 0,
            calls: (0, 0),
        }
    }

    /// `count` deals of the three hands that the seat cannot see, at random,
    /// each fitting what the calls so far have shown of it, as the four
    /// hands from the seat: its own, the one on its left, partner's and the
    /// one on its right.  When many tries give no deal that fits, one that
    /// does not is taken, as for the opening lead.
    pub fn deals(&self, rng: &mut impl Rng, count: usize) -> Vec<[Cards; 4]> {
        Unseen::within(self.hand, [self.left, self.partner, self.right]).ensemble(rng, self.hand, count, None)
    }

    /// Whether the three hands of `deal` that the seat cannot see, as
    /// [`Knowledge::deals`] gives them, fit what the calls have shown.
    pub fn fits(&self, deal: &[Cards; 4]) -> bool {
        [self.left, self.partner, self.right].iter().zip(&deal[1..]).all(|((min, max), hand)| {
            let values = hand.values();
            !min.exceeds(values) && !values.exceeds(*max)
        })
    }
}

/// Who declares a contract, from the seat that asks.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Declarer {
    Me,
    Partner,
    Left,
    Right,
}

impl Declarer {
    /// All four, in order.
    pub const ALL: [Declarer; 4] = [Declarer::Me, Declarer::Partner, Declarer::Left, Declarer::Right];

    /// The declarer's seat when `seat` asks.
    pub fn seat(self, seat: Seat) -> Seat {
        match self {
            Declarer::Me => seat,
            Declarer::Partner => seat + 2,
            Declarer::Left => seat + 1,
            Declarer::Right => seat + 3,
        }
    }

    /// Whether the asking seat's side declares.
    pub fn ours(self) -> bool {
        matches!(self, Declarer::Me | Declarer::Partner)
    }
}

/// Which tables a model has.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Shape {
    /// Each suit by its role (trumps, a side suit, or a suit at notrump):
    /// the seat's length and honours in it, its length beside the least that
    /// partner has shown, and its length and honours beside the least that
    /// the opponents have shown; and the points that partner and the
    /// opponents have shown, the most that partner has shown in trumps, who
    /// opened, where the seat sits, and how many calls the seat and its
    /// partner have made.  Some 65,000 numbers.
    Full,
    /// What a player counts: the seat's points (high cards, long cards and
    /// the high cards that are not protected), the least and the most points
    /// that partner has shown, the least that the opponents have shown; at a
    /// suit, the trumps that the seat and partner are known to have, the
    /// seat's short suits and its top trumps; at notrump, the seat's longest
    /// suit with partner's, how many suits it stops, and how many of the
    /// suits that the opponents have shown it does not; and the seat's points
    /// and partner's together, by the known fit.  Some 5,800 numbers.  How
    /// it counts the seat's points is its [`Count`].
    Small(Count),
    /// One set of tables for every kind of question, from the declaring
    /// side's point of view, crossed with a suit or notrump, or with whose
    /// side declares, only where a table needs it: the declaring and the
    /// defending side's least points, each by how well its looser hand is
    /// known, and the declaring side's known fit; the seat's long cards and
    /// unprotected high cards; at a suit, the seat's short suits and top
    /// trumps; at notrump, how many suits the seat stops and how many long
    /// suits are open; at a suit, the defending side's known trumps (see
    /// [`SHARED_SIZES`]).  Each kind has only its own fourteen `a_k`, or
    /// as a tree its thirteen `b`.  Some 690 numbers as a Gaussian; a tree
    /// has the tables once for each count of tricks that it asks about, as
    /// every kind's question of that count shares them, some 3,900 numbers.
    Shared,
    /// The first stage of a model in two: the tricks from the seat's hand and
    /// partner's exact points and length in trumps ([`Knowledge::exact`]),
    /// for a second stage to average over what the auction shows of partner.
    /// From the declaring side's point of view, as every kind shares the
    /// tables: its points by its trumps (3 or fewer to 11 or more) at a suit,
    /// and its points at notrump; the points are high-card points (0 to 40,
    /// the opponents having 40 less ours), or with [`Count::Lhcp`] ours in
    /// `lhcp` (0 to 45 or more) crossed with whose side declares, since the
    /// opponents' long cards are not known.  Beside them, the tables of the
    /// seat's own hand that its [`Extras`] name.  With none, 932 numbers in
    /// high-card points and 1,952 in `lhcp`.
    Exact(Count, Extras),
}

/// The tables of the seat's own hand that [`Shape::Exact`] has beside its
/// points, one bit each of [`Extras::TABLES`].
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Extras(pub u8);

impl Extras {
    /// None of them.
    pub const NONE: Extras = Extras(0);
    /// All of them.
    pub const ALL: Extras = Extras(63);
    /// Each table's name and size, every one crossed with whose side
    /// declares: the seat's high-card points that are not protected (0 to 6
    /// or more); at a suit, its short-suit points outside trumps (0 to 6 or
    /// more) by its trumps (0 to 6 or more), and its ace, king and queen of
    /// trumps (0 to 3).  Added one at a time to the points as a balanced
    /// tree, each helped, short suits most; how many suits the seat stops at
    /// notrump did not, as partner's stoppers matter as much as its own.
    /// The last, `shcp`, is the seat's `shcp` less its `hcp` (its short-suit
    /// points less its unprotected high-card points, from −1 or less to 4 or
    /// more): at a suit by its trumps (0 to 6 or more), and at notrump; it
    /// is to take the place of the first two together.  `switched` is the
    /// same but counts short-suit points at a suit only with 3 or more trumps
    /// to ruff with: with fewer, it is less the unprotected high-card points
    /// alone (from −3 or less to 4 or more).  `ntshcp` is `shcp`'s table at
    /// notrump alone, for beside the first two at a suit.
    pub const TABLES: [(&'static str, usize); 6] = [
        ("unprotected", 2 * 7),
        ("short", 2 * 7 * 7),
        ("top", 2 * 4),
        ("shcp", 2 * SHCP * 7 + 2 * SHCP),
        ("switched", 2 * SWITCHED * 7 + 2 * SHCP),
        ("ntshcp", 2 * SHCP),
    ];

    /// Whether it has table `i` of [`Extras::TABLES`].
    fn has(self, i: usize) -> bool {
        self.0 & (1 << i) != 0
    }
}

/// How [`Shape::Small`] counts the seat's own points, in its table of them
/// and in its table of points together by the fit.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Count {
    /// High-card points, with tables of their own for the long-card points
    /// and for the high-card points that are not protected.
    Parts,
    /// High-card points alone.
    Hcp,
    /// High-card points and long-card points (`lhcp`).
    Lhcp,
    /// Protected high-card points and short-card points (`shcp`).
    Shcp,
    /// As players count: `shcp` when the seat's side declares a suit in
    /// which the seat has three or more trumps but fewer than partner has
    /// shown (the short hand), and `lhcp` otherwise.
    Classic,
}

impl Shape {
    /// All of them, in order, with [`Shape::Exact`] in high-card points with
    /// no extra tables and with all of them, and in `lhcp` with all of them.
    pub const ALL: [Shape; 10] = [
        Shape::Full,
        Shape::Small(Count::Parts),
        Shape::Small(Count::Hcp),
        Shape::Small(Count::Lhcp),
        Shape::Small(Count::Shcp),
        Shape::Small(Count::Classic),
        Shape::Shared,
        Shape::Exact(Count::Hcp, Extras::NONE),
        Shape::Exact(Count::Hcp, Extras::ALL),
        Shape::Exact(Count::Lhcp, Extras::ALL),
    ];

    /// Its name in a model's file: for [`Shape::Exact`], `exact` or
    /// `exact-lhcp` followed by `+` and the name of each extra table, as in
    /// `exact+short+top`.
    pub fn name(self) -> String {
        match self {
            Shape::Full => "full".into(),
            Shape::Small(Count::Parts) => "small".into(),
            Shape::Small(Count::Hcp) => "small-hcp".into(),
            Shape::Small(Count::Lhcp) => "small-lhcp".into(),
            Shape::Small(Count::Shcp) => "small-shcp".into(),
            Shape::Small(Count::Classic) => "small-classic".into(),
            Shape::Shared => "shared".into(),
            Shape::Exact(count, extras) => {
                let mut name = String::from(if count == Count::Lhcp { "exact-lhcp" } else { "exact" });
                for (_, (table, _)) in Extras::TABLES.iter().enumerate().filter(|&(i, _)| extras.has(i)) {
                    name.push('+');
                    name.push_str(table);
                }
                name
            }
        }
    }

    /// The shape of [`Shape::name`] `name`.
    pub fn from_name(name: &str) -> Option<Shape> {
        let mut parts = name.split('+');
        let count = match parts.next()? {
            "exact" => Count::Hcp,
            "exact-lhcp" => Count::Lhcp,
            _ => return Shape::ALL.into_iter().find(|s| s.name() == name),
        };
        let mut extras = 0;
        for part in parts {
            extras |= 1 << Extras::TABLES.iter().position(|&(table, _)| table == part)?;
        }
        Some(Shape::Exact(count, Extras(extras)))
    }

    /// Whether every kind of question shares the tables.
    fn shares_tables(self) -> bool {
        matches!(self, Shape::Shared | Shape::Exact(..))
    }

    /// How many entries the tables of `s` have, and those of `v`, for all
    /// kinds of question.
    fn spread(self) -> usize {
        match self {
            Shape::Full => KINDS * TABLES,
            Shape::Small(_) => KINDS * SMALL_TABLES,
            Shape::Shared => SHARED_TABLES,
            Shape::Exact(count, extras) => exact_sizes(count, extras).iter().sum(),
        }
    }

    /// The pairs of neighbouring entries that a fit can tie together in each
    /// set of tables: none but [`Shape::Shared`]'s least points.
    #[cfg(test)]
    fn neighbours(self) -> Vec<(usize, usize)> {
        match self {
            Shape::Shared => shared_neighbours(),
            _ => Vec::new(),
        }
    }

    /// The entries that questions of `kind` can look up: their own tables,
    /// or all of them where every kind shares them.
    #[cfg(test)]
    fn kind_entries(self, kind: usize) -> std::ops::Range<usize> {
        match self {
            _ if self.shares_tables() => 0..self.spread(),
            _ => {
                let tables = self.spread() / KINDS;
                kind * tables..(kind + 1) * tables
            }
        }
    }

    /// How many numbers a Gaussian model of this shape has.
    pub fn size(self) -> usize {
        Form::Gaussian.size(self)
    }

    /// The entries of the tables of `s` that a question about `strain`
    /// declared by `declarer` looks up with `knowledge`; those of `v` are
    /// [`KINDS`] times the kind's entries further on.
    fn entries(self, knowledge: &Knowledge, strain: Option<Suit>, declarer: Declarer) -> Vec<u32> {
        match self {
            Shape::Full => full_entries(knowledge, strain, declarer),
            Shape::Small(count) => small_entries(knowledge, strain, declarer, count),
            Shape::Shared => shared_entries(knowledge, strain, declarer),
            Shape::Exact(count, extras) => exact_entries(knowledge, strain, declarer, count, extras),
        }
    }
}

/// How a model's chances of 0 to 13 tricks are made from its tables (see the
/// module's description).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Form {
    /// A Gaussian on the tricks, its mean and spread moved by the tables.
    Gaussian,
    /// A logistic regression for each question of a tree.
    Tree(Tree),
}

/// The questions of a [`Tree`]: one fewer than the counts of tricks.
const QUESTIONS: usize = 13;

impl Form {
    /// Its name in a model's file.
    pub fn name(self) -> &'static str {
        match self {
            Form::Gaussian => "gaussian",
            Form::Tree(_) => "tree",
        }
    }

    /// How many sets of tables a model of this form has: `s` and `v`, or
    /// one for each question.
    fn sets(self) -> usize {
        match self {
            Form::Gaussian => 2,
            Form::Tree(_) => QUESTIONS,
        }
    }

    /// How many numbers a model of this form and `shape` has: its tables,
    /// and for each kind the `a_k` or each question's `b`.
    pub fn size(self, shape: Shape) -> usize {
        self.sets() * shape.spread() + KINDS * self.numbers()
    }

    /// How many numbers each kind has beside its tables.
    fn numbers(self) -> usize {
        match self {
            Form::Gaussian => 14,
            Form::Tree(_) => QUESTIONS,
        }
    }
}

/// For each kind of question, a binary tree of questions that tells the
/// counts of tricks from 0 to 13 apart: each asks, of counts from `lo` to
/// `hi`, whether the tricks are at least `s`, for `s` from `lo + 1` to
/// `hi`, and then asks those below `s` and those from `s` on in turn.  It
/// is kept as the 13 values of `s` in preorder: a question, the questions
/// below it with fewer tricks, then those with more.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Tree([[u8; QUESTIONS]; KINDS]);

impl Tree {
    /// One count at a time from 0 up: at least 1?  If so, at least 2? …
    pub fn counting_up() -> Tree {
        Tree([std::array::from_fn(|j| j as u8 + 1); KINDS])
    }

    /// One count at a time from 13 down: all 13?  If not, at least 12? …
    pub fn counting_down() -> Tree {
        Tree([std::array::from_fn(|j| 13 - j as u8); KINDS])
    }

    /// For each kind, each range of counts split where the `weights` of
    /// the counts (of that kind's questions in a fit) on its two sides come
    /// nearest to even, so that each question's answer is as near an even
    /// chance as it can be until the ranges are small.
    pub fn balanced(weights: &[[f64; 14]; KINDS]) -> Tree {
        fn split(weights: &[f64; 14], lo: usize, hi: usize, out: &mut Vec<u8>) {
            if lo >= hi {
                return;
            }
            let total: f64 = weights[lo..=hi].iter().sum();
            let s = (lo + 1..=hi).min_by(|&a, &b| (2.0 * weights[a..=hi].iter().sum::<f64>() - total).abs().total_cmp(&(2.0 * weights[b..=hi].iter().sum::<f64>() - total).abs())).unwrap();
            out.push(s as u8);
            split(weights, lo, s - 1, out);
            split(weights, s, hi, out);
        }
        Tree(std::array::from_fn(|kind| {
            let mut out = Vec::with_capacity(QUESTIONS);
            split(&weights[kind], 0, 13, &mut out);
            out.try_into().unwrap()
        }))
    }

    /// Calls `visit` with each question on the way to `tricks` in the tree
    /// of `kind`, and whether the tricks are at least its `s`.
    fn walk(&self, kind: usize, tricks: usize, mut visit: impl FnMut(usize, bool)) {
        let (mut j, mut lo, mut hi) = (0, 0, 13);
        while lo < hi {
            let s = self.0[kind][j] as usize;
            let yes = tricks >= s;
            visit(j, yes);
            if yes {
                j += s - lo;
                lo = s;
            } else {
                j += 1;
                hi = s - 1;
            }
        }
    }

    /// Whether each kind's 13 values of `s` make a tree.
    fn is_whole(&self) -> bool {
        fn read(splits: &[u8], at: &mut usize, lo: usize, hi: usize) -> bool {
            if lo >= hi {
                return true;
            }
            let Some(&s) = splits.get(*at) else { return false };
            let s = s as usize;
            *at += 1;
            (lo + 1..=hi).contains(&s) && read(splits, at, lo, s - 1) && read(splits, at, s, hi)
        }
        self.0.iter().all(|splits| read(splits, &mut 0, 0, 13))
    }
}

/// The lengths that the holding tables tell apart: 0 to 8, and 9 or more.
const LENGTHS: usize = 10;
/// The seat's holding in a suit of each role: length and the ace, king,
/// queen and jack.
const HOLDING: usize = 3 * LENGTHS * 16;
/// The seat's length in a suit of each role (0 to 6 or more) beside the
/// least that partner has shown in it (0 to 6 or more).
const FIT: usize = 3 * 7 * 7;
/// The most that partner has shown in trumps.
const PARTNER_TRUMPS: usize = 14;
/// The seat's length (0 to 5 or more) and honours in a suit of each role,
/// beside the least that the opponents have shown in it between them (0 to 8
/// or more).
const AGAINST: usize = 3 * 9 * 6 * 16;
/// The least and the most points that partner has shown, in steps of 2.
const PARTNER_POINTS: usize = 19 * 20;
/// The least and the most points that the opponents have shown between
/// them, in steps of 2.
const THEIR_POINTS: usize = 21 * 21;
/// Who opened, and where the seat sits.
const WHO: usize = 4 * 4;
/// How many calls the seat and its partner have made.
const CALLS: usize = 4 * 4;

/// Where each table starts in a kind's tables, and how many entries a kind
/// has.
const AT_FIT: usize = HOLDING;
const AT_PARTNER_TRUMPS: usize = AT_FIT + FIT;
const AT_AGAINST: usize = AT_PARTNER_TRUMPS + PARTNER_TRUMPS;
const AT_PARTNER_POINTS: usize = AT_AGAINST + AGAINST;
const AT_THEIR_POINTS: usize = AT_PARTNER_POINTS + PARTNER_POINTS;
const AT_WHO: usize = AT_THEIR_POINTS + THEIR_POINTS;
const AT_CALLS: usize = AT_WHO + WHO;
const TABLES: usize = AT_CALLS + CALLS;

/// The small shape's tables: the seat's points (0 to 30), the least and the
/// most points that partner has shown (0 to 22, the most 22 for more), the
/// least that the opponents have shown between them in steps of 2, the
/// known fit (the seat's trumps and the least of partner's, or at notrump
/// the longest suit that the two hands are known to hold between them), the seat's short-suit
/// points outside trumps (3 a void, 2 a singleton, 1 a doubleton), its
/// ace, king and queen of trumps, how many suits it stops (the ace, the king
/// and one more, the queen and two, or the jack and three), and how many
/// suits that the opponents have shown five or more cards in between them it
/// does not stop (0, 1, 2 or more); and, because points are worth more
/// tricks with a fit, the seat's points and partner's least together (0 to
/// 40) with the known fit (6 or less, 7, 8, 9, or 10 or more); and the
/// seat's long-card points (0 to 6 or more) and the high-card points it holds
/// that are not protected (0 to 6 or more).  The points that the others have
/// shown are by [`Knowledge::points`].
const SMALL_POINTS: usize = 31;
const SMALL_PARTNER: usize = 23;
const SMALL_THEIRS: usize = 21;
const SMALL_FIT: usize = 14;
const SMALL_SHORT: usize = 10;
const SMALL_HONOURS: usize = 4;
const SMALL_STOPS: usize = 5;
const SMALL_OPEN: usize = 3;
const SMALL_TOGETHER: usize = 41 * 5;
const SMALL_LONG: usize = 7;
const SMALL_UNPROTECTED: usize = 7;
const SMALL_TABLES: usize = SMALL_POINTS
    + 2 * SMALL_PARTNER
    + SMALL_THEIRS
    + SMALL_FIT
    + SMALL_SHORT
    + SMALL_HONOURS
    + SMALL_STOPS
    + SMALL_OPEN
    + SMALL_TOGETHER
    + SMALL_LONG
    + SMALL_UNPROTECTED;

/// The shared shape's tables, by their sizes in order: the declaring
/// side's least points (0 to 31, and 32 or more) and the defending side's
/// (0 to 24, and 25 or more), each by the [`class`] of the side's hand that
/// is less well known; the declaring side's known fit (0 to 13: at a suit
/// its trumps, at notrump its longest suit, by the seat's own hand and the
/// least lengths that the calls have shown of the others), at a suit and at
/// notrump; and, for the seat's side declaring and for the other side, the
/// seat's long-card points (0 to 6 or more) and its high-card points that
/// are not protected (0 to 6 or more), at a suit its short-suit points
/// outside trumps (0 to 9) and its ace, king and queen of trumps, and at
/// notrump how many suits it stops and how many suits are open (0, 1, 2 or
/// more): when its side declares, those that the opponents have shown five
/// or more cards in between them and the seat does not stop, and when the
/// other side does, those that the seat's side is known to hold five or
/// more cards in; and at a suit the defending side's known trumps (0 to
/// 13), counted as the declaring side's fit is.  A side's least points are the least that its two hands
/// have shown, with the seat's own high-card points for its own hand.
const SHARED_SIZES: [usize; 10] = [CLASSES * DECLARING, CLASSES * DEFENDING, 2 * 14, 2 * 7, 2 * 7, 2 * 10, 2 * 4, 2 * 5, 2 * 3, 14];
const SHARED_TABLES: usize = CLASSES * (DECLARING + DEFENDING) + 2 * 14 + 2 * 7 + 2 * 7 + 2 * 10 + 2 * 4 + 2 * 5 + 2 * 3 + 14;
/// The values of the declaring and the defending side's least points.
const DECLARING: usize = 33;
const DEFENDING: usize = 26;
/// The classes of how well a hand's points are known.
const CLASSES: usize = 3;

/// How well a hand's points are known, by the width of the range that its
/// calls have shown: 0 within 6 points (the seat's own hand, a notrump
/// opening, a preempt), 1 within 15 (a pass, a limited bid), 2 more widely
/// or not at all.  These are where the widths that the calls show fall in
/// the data, and the few wide ranges below "not at all" are lumped with it.
fn class(width: u8) -> usize {
    match width {
        0..=6 => 0,
        7..=15 => 1,
        _ => 2,
    }
}

/// The pairs of neighbouring entries of [`Shape::Shared`]'s least points,
/// a point apart in the same class, that a fit can tie together.
#[cfg(test)]
fn shared_neighbours() -> Vec<(usize, usize)> {
    let mut out = Vec::new();
    let mut start = 0;
    for values in [DECLARING, DEFENDING] {
        for c in 0..CLASSES {
            let row = start + c * values;
            out.extend((row..row + values - 1).map(|e| (e, e + 1)));
        }
        start += CLASSES * values;
    }
    out
}

/// [`Shape::Shared`]'s entries.
fn shared_entries(knowledge: &Knowledge, strain: Option<Suit>, declarer: Declarer) -> Vec<u32> {
    let entry = |table: usize, index: usize| (SHARED_SIZES[..table].iter().sum::<usize>() + index) as u32;
    let hand = knowledge.hand;
    let values = hand.values();
    let ours = declarer.ours();
    // The tables crossed with whose side declares: the seat's first.
    let side = usize::from(!ours);
    // Each side's least points and the class of its hand less well known.
    let shown = |hand: &(HandValuation, HandValuation)| {
        let (least, most) = Knowledge::points(hand);
        (usize::from(least), class(most - least))
    };
    let (partner, left, right) = (shown(&knowledge.partner), shown(&knowledge.left), shown(&knowledge.right));
    let mine = (usize::from(values.hcp) + partner.0, partner.1);
    let theirs = (left.0 + right.0, left.1.max(right.1));
    let (declaring, defending) = if ours { (mine, theirs) } else { (theirs, mine) };
    // The known length of the declaring or the defending side's suit.
    let length = |declaring: bool, suit: Suit| {
        if declaring == ours {
            hand.in_suit(suit).len() + knowledge.partner.0.length[suit] as usize
        } else {
            knowledge.left.0.length[suit] as usize + knowledge.right.0.length[suit] as usize
        }
    };
    let fit = |suit: Suit| length(true, suit);
    let fit = match strain {
        Some(trumps) => fit(trumps),
        None => Suit::ALL.into_iter().map(fit).max().unwrap(),
    };
    let short_points: u8 = Suit::ALL.into_iter().map(|s| 3u8.saturating_sub(hand.in_suit(s).len() as u8)).sum();
    let unprotected = values.hcp - (values.shcp - short_points);
    let mut out = vec![
        entry(0, declaring.1 * DECLARING + declaring.0.min(DECLARING - 1)),
        entry(1, defending.1 * DEFENDING + defending.0.min(DEFENDING - 1)),
        entry(2, 14 * usize::from(strain.is_none()) + fit.min(13)),
        entry(3, 7 * side + usize::from(values.lhcp - values.hcp).min(6)),
        entry(4, 7 * side + usize::from(unprotected).min(6)),
    ];
    match strain {
        Some(trumps) => {
            let short: usize = Suit::ALL.into_iter().filter(|&s| s != trumps).map(|s| 3usize.saturating_sub(hand.in_suit(s).len())).sum();
            let top = [14, 13, 12].iter().filter(|&&rank| hand.contains(Card::new(trumps, rank))).count();
            out.extend([entry(5, 10 * side + short.min(9)), entry(6, 4 * side + top), entry(9, length(false, trumps).min(13))]);
        }
        None => {
            let stopped = Suit::ALL.into_iter().filter(|&s| stops(hand.in_suit(s), s)).count();
            let open = if ours {
                let theirs = |s: Suit| knowledge.left.0.length[s] as usize + knowledge.right.0.length[s] as usize;
                Suit::ALL.into_iter().filter(|&s| theirs(s) >= 5 && !stops(hand.in_suit(s), s)).count()
            } else {
                Suit::ALL.into_iter().filter(|&s| hand.in_suit(s).len() + knowledge.partner.0.length[s] as usize >= 5).count()
            };
            out.extend([entry(7, 5 * side + stopped), entry(8, 3 * side + open.min(2))]);
        }
    }
    out
}

/// The values of the declaring side's points in [`Shape::Exact`]'s tables,
/// and how many sides they are crossed with: high-card points 0 to 40, the
/// same for either side, or our `lhcp` 0 to 45 or more, crossed with whose
/// side declares.
fn exact_points(count: Count) -> (usize, usize) {
    if count == Count::Lhcp { (46, 2) } else { (41, 1) }
}

/// The columns of [`Shape::Exact`]'s declaring side's trumps: 3 or fewer to
/// 11 or more.
const FITS: usize = 9;

/// The sizes of [`Shape::Exact`]'s tables, in order: the points by the
/// trumps, the points at notrump, and the [`Extras::TABLES`] (none where
/// `extras` lacks them).
fn exact_sizes(count: Count, extras: Extras) -> [usize; 8] {
    let (points, sides) = exact_points(count);
    let extra = |i: usize| if extras.has(i) { Extras::TABLES[i].1 } else { 0 };
    [sides * points * FITS, sides * points, extra(0), extra(1), extra(2), extra(3), extra(4), extra(5)]
}

/// The values of the `switched` extra at a suit: −3 or less to 4 or more.
const SWITCHED: usize = 8;

/// The values of the `shcp` extra's `shcp` less `hcp`: −1 or less to 4 or
/// more.
const SHCP: usize = 6;

/// [`Shape::Exact`]'s entries.  Partner's points and trumps are the least
/// that `knowledge` shows, which [`Knowledge::exact`] makes exact.
fn exact_entries(knowledge: &Knowledge, strain: Option<Suit>, declarer: Declarer, count: Count, extras: Extras) -> Vec<u32> {
    let sizes = exact_sizes(count, extras);
    let entry = |table: usize, index: usize| (sizes[..table].iter().sum::<usize>() + index) as u32;
    let hand = knowledge.hand;
    let values = hand.values();
    let partner = &knowledge.partner.0;
    let ours = declarer.ours();
    // The tables crossed with whose side declares: the seat's first.
    let side = usize::from(!ours);
    let (range, _) = exact_points(count);
    // The declaring side's points, and the row of them that its side's
    // tables start at.
    let (points, row) = match count {
        Count::Lhcp => (usize::from(values.lhcp) + usize::from(partner.lhcp), side * range),
        _ => {
            let ours_points = usize::from(values.hcp) + usize::from(partner.hcp);
            (if ours { ours_points } else { 40usize.saturating_sub(ours_points) }, 0)
        }
    };
    let row = row + points.min(range - 1);
    // The seat's shcp less its hcp, from 0 for −1 or less.
    let shcp = (i32::from(values.shcp) - i32::from(values.hcp)).clamp(-1, 4) as usize + 1;
    let short_points: u8 = Suit::ALL.into_iter().map(|s| 3u8.saturating_sub(hand.in_suit(s).len() as u8)).sum();
    let unprotected = values.hcp - (values.shcp - short_points);
    let mut out = Vec::new();
    if extras.has(0) {
        out.push(entry(2, 7 * side + usize::from(unprotected).min(6)));
    }
    match strain {
        Some(trumps) => {
            let mine = hand.in_suit(trumps).len();
            let fit = mine + partner.length[trumps] as usize;
            let fit = if ours { fit } else { 13usize.saturating_sub(fit) };
            out.push(entry(0, row * FITS + fit.clamp(3, 11) - 3));
            if extras.has(1) {
                let short: usize = Suit::ALL.into_iter().filter(|&s| s != trumps).map(|s| 3usize.saturating_sub(hand.in_suit(s).len())).sum();
                out.push(entry(3, (7 * side + short.min(6)) * 7 + mine.min(6)));
            }
            if extras.has(2) {
                let top = [14, 13, 12].iter().filter(|&&rank| hand.contains(Card::new(trumps, rank))).count();
                out.push(entry(4, 4 * side + top));
            }
            if extras.has(3) {
                out.push(entry(5, (SHCP * side + shcp) * 7 + mine.min(6)));
            }
            if extras.has(4) {
                let count = if mine >= 3 { i32::from(values.shcp) - i32::from(values.hcp) } else { -i32::from(unprotected) };
                out.push(entry(6, (SWITCHED * side + (count.clamp(-3, 4) + 3) as usize) * 7 + mine.min(6)));
            }
        }
        None => {
            out.push(entry(1, row));
            if extras.has(3) {
                out.push(entry(5, 2 * SHCP * 7 + SHCP * side + shcp));
            }
            if extras.has(4) {
                out.push(entry(6, 2 * SWITCHED * 7 + SHCP * side + shcp));
            }
            if extras.has(5) {
                out.push(entry(7, SHCP * side + shcp));
            }
        }
    }
    out
}

/// The kinds of question: who declares, and notrump or a suit.
const KINDS: usize = 8;

/// The kind of a question about `strain` declared by `declarer`.
fn kind(strain: Option<Suit>, declarer: Declarer) -> usize {
    declarer as usize * 2 + usize::from(strain.is_none())
}

/// The coordinate of `k` tricks that `s` multiplies.
fn coordinate(k: usize) -> f64 {
    (k as f64 - 6.5) / 3.25
}

/// Whether `held` stops a suit at notrump: the ace, the king and one more,
/// the queen and two, or the jack and three.
fn stops(held: Cards, suit: Suit) -> bool {
    let has = |rank: u8| held.contains(Card::new(suit, rank));
    has(14) || (has(13) && held.len() >= 2) || (has(12) && held.len() >= 3) || (has(11) && held.len() >= 4)
}

/// [`Shape::Small`]'s entries.
fn small_entries(knowledge: &Knowledge, strain: Option<Suit>, declarer: Declarer, count: Count) -> Vec<u32> {
    // The tables in order, and where each starts.
    const SIZES: [usize; 12] = [
        SMALL_POINTS,
        SMALL_PARTNER,
        SMALL_PARTNER,
        SMALL_THEIRS,
        SMALL_FIT,
        SMALL_SHORT,
        SMALL_HONOURS,
        SMALL_STOPS,
        SMALL_OPEN,
        SMALL_TOGETHER,
        SMALL_LONG,
        SMALL_UNPROTECTED,
    ];
    let base = kind(strain, declarer) * SMALL_TABLES;
    let entry = |table: usize, index: usize| (base + SIZES[..table].iter().sum::<usize>() + index.min(SIZES[table] - 1)) as u32;
    let hand = knowledge.hand;
    let fit = |suit: Suit| hand.in_suit(suit).len() + knowledge.partner.0.length[suit] as usize;
    let values = hand.values();
    let partner = Knowledge::points(&knowledge.partner);
    let theirs = Knowledge::points(&knowledge.left).0 as usize + Knowledge::points(&knowledge.right).0 as usize;
    // The seat's points by their parts: high cards, long cards (one for
    // each card past four in a suit), and the high cards that are not
    // protected (a singleton king or queen, a doubleton queen, a jack with
    // fewer than two others).  Short cards are in a table of their own at a
    // suit.
    let short_points: u8 = Suit::ALL.into_iter().map(|s| 3u8.saturating_sub(hand.in_suit(s).len() as u8)).sum();
    let unprotected = values.hcp - (values.shcp - short_points);
    let mine = match count {
        Count::Parts | Count::Hcp => values.hcp,
        Count::Lhcp => values.lhcp,
        Count::Shcp => values.shcp,
        Count::Classic => match strain {
            Some(trumps) if declarer.ours() => {
                let length = hand.in_suit(trumps).len();
                if length >= 3 && length < knowledge.partner.0.length[trumps] as usize { values.shcp } else { values.lhcp }
            }
            _ => values.lhcp,
        },
    };
    let mut out = vec![entry(0, mine as usize), entry(1, partner.0 as usize), entry(2, partner.1 as usize), entry(3, theirs / 2)];
    if count == Count::Parts {
        out.extend([entry(10, (values.lhcp - values.hcp) as usize), entry(11, unprotected as usize)]);
    }
    let longest = Suit::ALL.into_iter().max_by_key(|&s| fit(s)).unwrap();
    let known = fit(strain.unwrap_or(longest));
    let together = (mine as usize + partner.0 as usize).min(40);
    out.push(entry(9, together * 5 + known.clamp(6, 10) - 6));
    match strain {
        Some(trumps) => {
            let short: usize = Suit::ALL.into_iter().filter(|&s| s != trumps).map(|s| 3usize.saturating_sub(hand.in_suit(s).len())).sum();
            let top = [14, 13, 12].iter().filter(|&&rank| hand.contains(Card::new(trumps, rank))).count();
            out.extend([entry(4, fit(trumps)), entry(5, short), entry(6, top)]);
        }
        None => {
            let theirs = |s: Suit| knowledge.left.0.length[s] as usize + knowledge.right.0.length[s] as usize;
            let stopped = Suit::ALL.into_iter().filter(|&s| stops(hand.in_suit(s), s)).count();
            let open = Suit::ALL.into_iter().filter(|&s| theirs(s) >= 5 && !stops(hand.in_suit(s), s)).count();
            out.extend([entry(4, known), entry(7, stopped), entry(8, open)]);
        }
    }
    out
}

/// [`Shape::Full`]'s entries.
fn full_entries(knowledge: &Knowledge, strain: Option<Suit>, declarer: Declarer) -> Vec<u32> {
    let base = kind(strain, declarer) * TABLES;
    let hand = knowledge.hand;
    let mut out = Vec::with_capacity(16);
    for suit in Suit::ALL {
        let role = match strain {
            None => 2,
            Some(trumps) if trumps == suit => 0,
            Some(_) => 1,
        };
        let held = hand.in_suit(suit);
        let length = held.len();
        let honours = [14, 13, 12, 11]
            .iter()
            .enumerate()
            .filter(|&(_, &rank)| held.contains(Card::new(suit, rank)))
            .map(|(i, _)| 1 << i)
            .sum::<usize>();
        let partner = (knowledge.partner.0.length[suit] as usize).min(6);
        let theirs = (knowledge.left.0.length[suit] as usize + knowledge.right.0.length[suit] as usize).min(8);
        out.push(base + (role * LENGTHS + length.min(LENGTHS - 1)) * 16 + honours);
        out.push(base + AT_FIT + (role * 7 + partner) * 7 + length.min(6));
        out.push(base + AT_AGAINST + ((role * 9 + theirs) * 6 + length.min(5)) * 16 + honours);
        if role == 0 {
            out.push(base + AT_PARTNER_TRUMPS + (knowledge.partner.1.length[suit] as usize).min(13));
        }
    }
    let (least, most) = Knowledge::points(&knowledge.partner);
    out.push(base + AT_PARTNER_POINTS + (least as usize / 2).min(18) * 20 + (most as usize / 2).min(19));
    let (left, right) = (Knowledge::points(&knowledge.left), Knowledge::points(&knowledge.right));
    let their_least = (left.0 as usize + right.0 as usize).min(40) / 2;
    let their_most = (left.1 as usize + right.1 as usize).min(40) / 2;
    out.push(base + AT_THEIR_POINTS + their_least * 21 + their_most);
    out.push(base + AT_WHO + knowledge.opener as usize * 4 + knowledge.position as usize);
    out.push(base + AT_CALLS + knowledge.calls.0 as usize * 4 + knowledge.calls.1 as usize);
    out.into_iter().map(|e| e as u32).collect()
}

/// The chances of 0 to 13 tricks by `params`, of a model of `form` and
/// `shape`, for the entries `entries` of a question of kind `kind`.
fn chances(form: Form, shape: Shape, params: &[f64], entries: &[u32], kind: usize) -> [f64; 14] {
    match form {
        Form::Gaussian => gaussian_chances(shape, params, entries, kind),
        Form::Tree(tree) => {
            let yes: [f64; QUESTIONS] = std::array::from_fn(|j| 1.0 / (1.0 + (-question_exponent(&tree, shape, params, entries, kind, j)).exp()));
            std::array::from_fn(|k| {
                let mut p = 1.0;
                tree.walk(kind, k, |j, at_least| p *= if at_least { yes[j] } else { 1.0 - yes[j] });
                p
            })
        }
    }
}

/// The exponent `b + w` of question `j` of `tree` and `shape`, for the
/// entries `entries` of a question of kind `kind`.
fn question_exponent(tree: &Tree, shape: Shape, params: &[f64], entries: &[u32], kind: usize, j: usize) -> f64 {
    let spread = shape.spread();
    let set = question_set(tree, shape, kind, j);
    params[QUESTIONS * spread + kind * QUESTIONS + j] + entries.iter().map(|&e| params[set * spread + e as usize]).sum::<f64>()
}

/// Which set of tables question `j` of the tree of `kind` looks up: for
/// a shape whose tables every kind shares, the set of the count
/// `s` that it asks about (at least `s` tricks), so that a set asks the same
/// of every kind, whose trees may differ; for the other shapes, whose kinds
/// have tables of their own, the question's place in the tree.
fn question_set(tree: &Tree, shape: Shape, kind: usize, j: usize) -> usize {
    match shape {
        _ if shape.shares_tables() => tree.0[kind][j] as usize - 1,
        _ => j,
    }
}

/// [`chances`] for [`Form::Gaussian`].
fn gaussian_chances(shape: Shape, params: &[f64], entries: &[u32], kind: usize) -> [f64; 14] {
    let spread = shape.spread();
    let s: f64 = entries.iter().map(|&e| params[e as usize]).sum();
    let v: f64 = entries.iter().map(|&e| params[spread + e as usize]).sum();
    let scores: [f64; 14] = std::array::from_fn(|k| {
        let t = coordinate(k);
        params[2 * spread + kind * 14 + k] + t * s - t * t * v
    });
    let most = scores.iter().copied().fold(f64::MIN, f64::max);
    let odds = scores.map(|x| (x - most).exp());
    let sum: f64 = odds.iter().sum();
    odds.map(|o| o / sum)
}

/// A fitted model of tricks (see the module's description).
#[derive(Clone, Debug)]
pub struct TricksModel {
    form: Form,
    shape: Shape,
    params: Vec<f64>,
}

impl TricksModel {
    /// The chances that `declarer`'s side takes 0 to 13 tricks in `strain`
    /// (`None` for notrump), by what the seat of `knowledge` knows.
    pub fn chances(&self, knowledge: &Knowledge, strain: Option<Suit>, declarer: Declarer) -> [f64; 14] {
        chances(self.form, self.shape, &self.params, &self.shape.entries(knowledge, strain, declarer), kind(strain, declarer))
    }

    /// The chances that `declarer`'s side takes 0 to 13 tricks in `strain`,
    /// by a model of [`Shape::Exact`] as the first stage of a model in two:
    /// the mean of its chances over `deals` of the four hands from the seat
    /// ([`Knowledge::deals`]), each told the seat's hand and partner's.
    pub fn chances_over(&self, deals: &[[Cards; 4]], strain: Option<Suit>, declarer: Declarer) -> [f64; 14] {
        let mut sum = [0.0; 14];
        for &[mine, _, partner, _] in deals {
            let chances = self.chances(&Knowledge::exact(mine, partner), strain, declarer);
            sum.iter_mut().zip(chances).for_each(|(s, p)| *s += p);
        }
        sum.map(|s| s / deals.len() as f64)
    }

    /// The chance that `declarer`'s side takes at least `tricks` tricks.
    pub fn at_least(&self, knowledge: &Knowledge, strain: Option<Suit>, declarer: Declarer, tricks: usize) -> f64 {
        self.chances(knowledge, strain, declarer)[tricks.min(14)..].iter().sum()
    }

    /// The chances that `declarer`'s side takes 0 to 13 tricks in `strain`
    /// if experts played the cards: [`TricksModel::chances`], which a model
    /// fitted to double dummy after a robot's opening lead gives (`bid-data
    /// --double-dummy`), moved by [`as_experts_play`].
    pub fn chances_by_experts(&self, knowledge: &Knowledge, strain: Option<Suit>, declarer: Declarer) -> [f64; 14] {
        as_experts_play(self.chances(knowledge, strain, declarer), strain)
    }

    /// The model written by [`TricksModel::write`] to `text`.
    pub fn from_text(text: &str) -> Option<TricksModel> {
        let mut lines = text.lines();
        let mut header = lines.next()?.strip_prefix("TRICKS1 ")?.split(' ');
        let name = header.next()?;
        let shape = Shape::from_name(name)?;
        let form = match header.next() {
            None => Form::Gaussian,
            Some("tree") => {
                let mut kind = || -> Option<[u8; QUESTIONS]> { lines.next()?.split(' ').map(|s| s.parse().ok()).collect::<Option<Vec<u8>>>()?.try_into().ok() };
                let tree = Tree([(); KINDS].map(|_| kind()).into_iter().collect::<Option<Vec<_>>>()?.try_into().ok()?);
                tree.is_whole().then_some(Form::Tree(tree))?
            }
            Some(_) => return None,
        };
        let params: Vec<f64> = lines.map(|l| l.trim().parse().ok()).collect::<Option<_>>()?;
        (params.len() == form.size(shape)).then_some(TricksModel { form, shape, params })
    }

    /// The model as text: a header with its shape's name and its form's
    /// (none for [`Form::Gaussian`], as before there were others), for a
    /// tree a line of each kind's 13 values of `s`, then one number a line.
    pub fn to_text(&self) -> String {
        let mut out = match self.form {
            Form::Gaussian => format!("TRICKS1 {}\n", self.shape.name()),
            Form::Tree(tree) => {
                let mut out = format!("TRICKS1 {} tree\n", self.shape.name());
                for splits in tree.0 {
                    out.push_str(&splits.map(|s| s.to_string()).join(" "));
                    out.push('\n');
                }
                out
            }
        };
        for p in &self.params {
            out.push_str(&format!("{p}\n"));
        }
        out
    }
}

/// The chance that experts' play costs the declarer a trick against double
/// dummy after a robot's opening lead, at notrump.  Experts, in
/// Pavlicek's count of tournament deals (<https://www.rpbridge.net/8j45.htm>),
/// take 0.20 tricks fewer than double dummy after the opening lead, and
/// their leads give the declarer 0.36 more than double dummy would; our
/// robot's leads give 0.47, or 0.11 more than experts'.  So the declarer
/// takes 0.31 fewer with experts than double dummy after our lead.
pub const NOTRUMP_EXPERT_LOSS: f64 = 0.31;

/// [`NOTRUMP_EXPERT_LOSS`] in a suit: experts take 0.15 tricks fewer than
/// double dummy after the lead, and our leads give the declarer 0.01 more
/// than theirs.
pub const SUIT_EXPERT_LOSS: f64 = 0.16;

/// `chances` of 0 to 13 tricks for the declarer's side, by double dummy
/// after a robot's opening lead, made into chances when experts play: with
/// the chance [`NOTRUMP_EXPERT_LOSS`] or [`SUIT_EXPERT_LOSS`] the declarer
/// takes a trick fewer (unless it has none), so the mean falls by that
/// much and the chances still add up to one.  It is only a mean from
/// published counts, the same for every deal, and its numbers are for all
/// contracts (games lose 0.21 after the lead, against 0.16 for all), so it
/// is rough.
pub fn as_experts_play(chances: [f64; 14], strain: Option<Suit>) -> [f64; 14] {
    let p = if strain.is_none() { NOTRUMP_EXPERT_LOSS } else { SUIT_EXPERT_LOSS };
    // A declarer with no tricks has none to lose.
    std::array::from_fn(|k| if k == 0 { chances[0] } else { (1.0 - p) * chances[k] } + p * chances.get(k + 1).copied().unwrap_or(0.0))
}

/// The score of the declaring side, not vulnerable, of a contract of `level`
/// in `strain`, `doubled` or not, that takes `tricks` tricks.
pub fn score(level: usize, strain: Option<Suit>, doubled: bool, tricks: usize) -> i32 {
    let need = level + 6;
    if tricks < need {
        let down = (need - tricks) as i32;
        return if doubled { -(100 + 200 * (down - 1).min(2) + 300 * (down - 3).max(0)) } else { -50 * down };
    }
    let per = match strain {
        None | Some(Suit::Hearts | Suit::Spades) => 30,
        Some(_) => 20,
    };
    let factor = if doubled { 2 } else { 1 };
    let contracted = factor * (per * level as i32 + if strain.is_none() { 10 } else { 0 });
    let over = (tricks - need) as i32 * if doubled { 100 } else { per };
    let bonus = if contracted >= 100 { 300 } else { 50 };
    let slam = match level {
        6 => 500,
        7 => 1000,
        _ => 0,
    };
    contracted + over + bonus + slam + if doubled { 50 } else { 0 }
}

/// International match points for a difference of `points`.
pub fn imps(points: i32) -> i32 {
    const STEPS: [i32; 24] =
        [20, 50, 90, 130, 170, 220, 270, 320, 370, 430, 500, 600, 750, 900, 1100, 1300, 1500, 1750, 2000, 2250, 2500, 3000, 3500, 4000];
    let n = STEPS.iter().filter(|&&s| points.abs() >= s).count() as i32;
    n * points.signum()
}

#[cfg(test)]
mod tests;
