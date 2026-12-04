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
//! declares, and notrump or a suit) has its own tables.
//!
//! That is the [`Form::Gaussian`].  A model of the [`Form::Steps`] instead
//! has a logistic regression for each step from `k` tricks to `k + 1`, for
//! `k` from 0 to 12, on the same tables: the chance `h_k` that the declarer's
//! side, having taken `k` tricks, takes no more is
//!
//! ```text
//! h_k = 1 / (1 + exp(−b_k − w_k)),   P(k) = h_k (1 − h_0) ⋯ (1 − h_{k−1}),
//! ```
//!
//! where `w_k` is a sum of one entry from each of the step's own tables and
//! the `b_k` are thirteen numbers, and `h_13` is 1.  Any chances of 0 to 13
//! tricks can be written so, and the log-likelihood is the sum of the 13
//! regressions', each fitted on the questions that took at least `k` tricks,
//! so that it too is concave and has one best answer.  Each kind of question
//! has its own tables and `b_k` here as well.
//!
//! Which tables a model has is its [`Shape`]: the full shape looks at each
//! suit's holding beside what the others have shown, as a yardstick of what
//! the data allow, and the small one at the few things a player counts.

use super::Convention;
use crate::{Bid, Seat};
use bridge_deck::{Card, Cards, HandValuation, Suit};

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
    /// All of them, in order.
    pub const ALL: [Shape; 6] = [
        Shape::Full,
        Shape::Small(Count::Parts),
        Shape::Small(Count::Hcp),
        Shape::Small(Count::Lhcp),
        Shape::Small(Count::Shcp),
        Shape::Small(Count::Classic),
    ];

    /// Its name in a model's file.
    pub fn name(self) -> &'static str {
        match self {
            Shape::Full => "full",
            Shape::Small(Count::Parts) => "small",
            Shape::Small(Count::Hcp) => "small-hcp",
            Shape::Small(Count::Lhcp) => "small-lhcp",
            Shape::Small(Count::Shcp) => "small-shcp",
            Shape::Small(Count::Classic) => "small-classic",
        }
    }

    /// How many entries each kind of question has in the tables of `s`, and
    /// in those of `v`.
    fn tables(self) -> usize {
        match self {
            Shape::Full => TABLES,
            Shape::Small(_) => SMALL_TABLES,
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
        }
    }
}

/// How a model's chances of 0 to 13 tricks are made from its tables (see the
/// module's description).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Form {
    /// A Gaussian on the tricks, its mean and spread moved by the tables.
    Gaussian,
    /// A logistic regression for each step from `k` tricks to `k + 1`.
    Steps,
}

/// The steps from `k` tricks to `k + 1` of [`Form::Steps`], for `k` from 0
/// to 12.
const STEPS: usize = 13;

impl Form {
    /// Both, in order.
    pub const ALL: [Form; 2] = [Form::Gaussian, Form::Steps];

    /// Its name in a model's file.
    pub fn name(self) -> &'static str {
        match self {
            Form::Gaussian => "gaussian",
            Form::Steps => "steps",
        }
    }

    /// How many sets of tables a model of this form has: `s` and `v`, or
    /// one for each step.
    fn sets(self) -> usize {
        match self {
            Form::Gaussian => 2,
            Form::Steps => STEPS,
        }
    }

    /// How many numbers a model of this form and `shape` has: its tables,
    /// and for each kind the `a_k` or the `b_k`.
    pub fn size(self, shape: Shape) -> usize {
        self.sets() * KINDS * shape.tables() + KINDS * self.numbers()
    }

    /// How many numbers each kind has beside its tables.
    fn numbers(self) -> usize {
        match self {
            Form::Gaussian => 14,
            Form::Steps => STEPS,
        }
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
        Form::Steps => {
            let stops = stops_at(shape, params, entries, kind);
            let mut going = 1.0;
            std::array::from_fn(|k| {
                let p = going * stops.get(k).copied().unwrap_or(1.0);
                going *= 1.0 - stops.get(k).copied().unwrap_or(1.0);
                p
            })
        }
    }
}

/// The exponents `b_k + w_k` of a model of [`Form::Steps`] and `shape`, for
/// the entries `entries` of a question of kind `kind`.
fn step_exponents(shape: Shape, params: &[f64], entries: &[u32], kind: usize) -> [f64; STEPS] {
    let spread = KINDS * shape.tables();
    std::array::from_fn(|k| params[STEPS * spread + kind * STEPS + k] + entries.iter().map(|&e| params[k * spread + e as usize]).sum::<f64>())
}

/// The chances `h_k` that the declarer's side, having taken `k` tricks,
/// takes no more, by a model of [`Form::Steps`].
fn stops_at(shape: Shape, params: &[f64], entries: &[u32], kind: usize) -> [f64; STEPS] {
    step_exponents(shape, params, entries, kind).map(|x| 1.0 / (1.0 + (-x).exp()))
}

/// [`chances`] for [`Form::Gaussian`].
fn gaussian_chances(shape: Shape, params: &[f64], entries: &[u32], kind: usize) -> [f64; 14] {
    let spread = KINDS * shape.tables();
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
        let shape = Shape::ALL.into_iter().find(|s| s.name() == name)?;
        let form = match header.next() {
            None => Form::Gaussian,
            Some(name) => Form::ALL.into_iter().find(|f| f.name() == name)?,
        };
        let params: Vec<f64> = lines.map(|l| l.trim().parse().ok()).collect::<Option<_>>()?;
        (params.len() == form.size(shape)).then_some(TricksModel { form, shape, params })
    }

    /// The model as text: a header with its shape's name and its form's
    /// (none for [`Form::Gaussian`], as before there were others), then one
    /// number a line.
    pub fn to_text(&self) -> String {
        let mut out = match self.form {
            Form::Gaussian => format!("TRICKS1 {}\n", self.shape.name()),
            form => format!("TRICKS1 {} {}\n", self.shape.name(), form.name()),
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
