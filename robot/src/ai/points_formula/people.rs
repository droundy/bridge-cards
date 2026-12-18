//! The count for people: the count of our side's points that a player can
//! make at the table, from the seat's own hand and partner's hand as the
//! calls have told it, the same for games and for slams
//! (`robot/slam-model.md`).  Partner's points are a single number from the
//! range its calls have shown, and its cards in each suit another, each
//! the mean of the hands that fit what the calls have shown; the seat's own
//! hand is its suit high card points in the trump suit (`shcp_in`, before
//! rounding down).  Up to game a point for each trump beyond two in the
//! hand that holds them stands for its short suits, partner's for ours and
//! an opponent's for theirs, and for slams partner's count half as much;
//! partner's short suits count once shown.  The count is the same function for every contract; only its
//! weights and its lines differ between the contracts up to game, which are
//! fitted to the deals at which the judgement bids ([`TOLD`]), and slams,
//! at the lines of 31½ and 35½ points at a suit and 30 and 34 at notrump.

use super::{density, normal, own_count, real_play, short_halves, stack, Table};
use bridge_deck::{HandValuation, Suit};

/// The least and the most points of a hand: none and all 37 where nothing
/// is shown.
const ANY_POINTS: (f64, f64) = (0.0, 37.0);

/// What the bounds `(min, max)` of a hand's calls have shown of its points,
/// in high-card points, as the least and the most ([`ANY_POINTS`] where
/// they show neither): the ranges of every count that they bound, each
/// taken 1 lower if it is in long or suit high card points, as the count
/// for slams found (`robot/slam-model.md`), and put together.
fn points_shown((min, max): &(HandValuation, HandValuation)) -> (f64, f64) {
    let most = HandValuation::MAX;
    // Each count's least, most, most possible, and how far it reads above
    // high-card points.
    let mut counts = vec![
        (f64::from(min.hcp), f64::from(max.hcp), f64::from(most.hcp), 0.0),
        (f64::from(min.lhcp), f64::from(max.lhcp), f64::from(most.lhcp), 1.0),
        (min.shcp(), max.shcp(), most.shcp(), 1.0),
    ];
    counts.extend(Suit::ALL.map(|suit| (f64::from(min.shcp_in[suit]), f64::from(max.shcp_in[suit]), f64::from(most.shcp_in[suit]), 1.0)));
    let least = counts.iter().filter(|c| c.0 > 0.0).map(|&(lo, _, _, shift)| (lo - shift).max(0.0)).reduce(f64::max);
    let most = counts.iter().filter(|c| c.1 < c.2).map(|&(_, hi, _, shift)| (hi - shift).max(0.0)).reduce(f64::min);
    let lo = least.unwrap_or(ANY_POINTS.0);
    (lo, most.map_or(ANY_POINTS.1, |hi| hi.max(lo)))
}

/// The counts of the three hands that the seat does not see, their points
/// or their cards in each suit, as a normal distribution: dealt from the
/// cards that the seat does not hold, and then conditioned on what each
/// hand's calls have shown of each count in turn ([`Normal::restrict`]).
/// Its covariance carries what the deal fixes, that the hands' points and
/// a suit's cards add up to what the seat does not hold and a hand's cards
/// to 13, so a count that the calls push up pushes the others down.
struct Normal {
    mean: Vec<f64>,
    covariance: Vec<Vec<f64>>,
}

impl Normal {
    /// The counts of the three hands, each the sum over 13 cards dealt from
    /// the seat's 39 unseen cards of a quantity whose mean over those cards
    /// is `per_card[k]` for the count `k` of a hand, and whose covariance
    /// between the counts `k` and `l` is `between(k, l)`.  The hands are
    /// dealt without replacement, so a hand's covariances are 13 · 26/38
    /// those of a card, and two hands' are minus half a hand's.
    fn dealt(per_card: &[f64], between: impl Fn(usize, usize) -> f64) -> Normal {
        let counts = per_card.len();
        let hand = 13.0 * 26.0 / 38.0;
        let mean = (0..3).flat_map(|_| per_card.iter().map(|m| 13.0 * m)).collect();
        let covariance = (0..3 * counts)
            .map(|i| (0..3 * counts).map(|j| hand * between(i % counts, j % counts) * if i / counts == j / counts { 1.0 } else { -0.5 }).collect())
            .collect();
        Normal { mean, covariance }
    }

    /// Conditions the distribution on the `i`th count lying from `lo` to
    /// `hi` (counted as whole numbers, so half a unit beyond each end):
    /// that count's distribution cut to the range, kept as normal with the
    /// mean and variance of the cut one, and the others moved with it by
    /// their covariances.
    fn restrict(&mut self, i: usize, (lo, hi): (f64, f64), (least, most): (f64, f64)) {
        let (mean, variance) = (self.mean[i], self.covariance[i][i]);
        if variance <= 1e-9 || (lo <= least && hi >= most) {
            return;
        }
        let spread = variance.sqrt();
        // The ends in units of the spread, their densities and the share of
        // the distribution between them; an end at the edge is no end.
        let end = |x: f64, open: bool| if open { None } else { Some((x - mean) / spread) };
        let (a, b) = (end(lo - 0.5, lo <= least), end(hi + 0.5, hi >= most));
        let (pa, pb) = (a.map_or(0.0, density), b.map_or(0.0, density));
        let (xa, xb) = (a.map_or(0.0, |a| a * density(a)), b.map_or(0.0, |b| b * density(b)));
        let within = b.map_or(1.0, normal) - a.map_or(0.0, normal);
        let (shift, kept) = if within > 1e-12 {
            let r = (pa - pb) / within;
            (spread * r, (1.0 + (xa - xb) / within - r * r).max(0.0))
        } else {
            (mean.clamp(lo, hi) - mean, 0.0)
        };
        self.condition(i, shift, kept);
    }

    /// Conditions the distribution on the `i`th count having `mean` and
    /// `variance`, as the hands with which a judged bid is made have
    /// ([`Told::new`]): its distribution made that normal, no wider than it
    /// was, and the others moved with it by their covariances.
    fn set(&mut self, i: usize, mean: f64, variance: f64) {
        let was = self.covariance[i][i];
        if was <= 1e-9 {
            return;
        }
        self.condition(i, mean - self.mean[i], (variance / was).min(1.0));
    }

    /// Moves the `i`th count's mean by `shift` and keeps `kept` of its
    /// variance, moving the others with it by their covariances.
    fn condition(&mut self, i: usize, shift: f64, kept: f64) {
        let variance = self.covariance[i][i];
        let column: Vec<f64> = self.covariance.iter().map(|row| row[i]).collect();
        for (j, row) in self.covariance.iter_mut().enumerate() {
            self.mean[j] += column[j] / variance * shift;
            for (k, c) in row.iter_mut().enumerate() {
                *c -= column[j] * column[k] / variance * (1.0 - kept);
            }
        }
    }
}

/// What the shape of the declaring side adds to its count up to game, for
/// ours and for theirs: so much for each trump beyond two in the hand that
/// holds them (partner's for ours, and for theirs the opponent's who has
/// shown more of them), which stands for that hand's short suits that it
/// has not shown, as a
/// hand with more trumps is shorter elsewhere and has the trumps to ruff
/// with; less so much for each trump that the side's fit is short of six,
/// as the [`TOLD`] lines go no lower than six trumps.  Fitted with the
/// lines (`count_partner_as_told`: 0.91 and 2.11 for ours, 0.99 and 2.18
/// for theirs), and rounded.  Which side suits a hand has shown, and the
/// shortest suit that those leave it for sure, add little once its trumps
/// are counted.  Partner's shown short suits count besides, as for slams:
/// at the judgement's decision points up to game they are too rare (90 of a
/// million questions) to fit, so they take the slams' rates.
pub(crate) const SHAPE: [Shape; 2] = [Shape { trump: 1.0, short_of_six: 2.0 }, Shape { trump: 1.0, short_of_six: 2.0 }];

/// What the shape of one side adds to its count up to game ([`SHAPE`]).
#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) struct Shape {
    /// Points for each trump beyond two in the hand that holds them.
    pub(crate) trump: f64,
    /// Points taken off for each trump that the fit is short of six.
    pub(crate) short_of_six: f64,
}

/// Partner as the calls have told it, for the count for people.
#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) struct Told {
    /// Partner's high-card points: their mean when the three other hands
    /// are dealt the points that the seat does not hold, each within the
    /// range its calls have shown ([`Normal`]); to the nearest half point,
    /// as people count.  An opener shown 11 to 21 counts about 13½, and a
    /// hand that has shown nothing what the passes of the others leave it.
    pub(crate) points: f64,
    /// How far either way of `points` the lower and the upper half of
    /// partner's hands lie, for an invitation that partner accepts with the
    /// upper half: the means of the two halves of a normal, √(2/π) of its
    /// standard deviation, that of partner's points in the same
    /// distribution as `points`.  A range from 12 to 14 counts ±0.7.
    pub(crate) spread: f64,
    /// The standard deviation of partner's points about `points`, which
    /// widens the curve of the count for people up to game
    /// ([`people_chance`]): the curve of a count that knew partner's points
    /// convolved with their normal distribution.
    pub(crate) sd: f64,
    /// The share of partner's hands that this stands for: 1 for partner as
    /// a whole, and less for one of its shapes ([`Told::shapes`]).
    pub(crate) weight: f64,
    /// Partner's cards in each suit, by the suit's number: their mean when
    /// the three other hands are dealt the cards that the seat does not
    /// hold, each with the cards in each suit that its calls have shown
    /// ([`Normal`]).  Five or more shown counts about 5¼.
    pub(crate) length: [f64; 4],
    /// The most cards that partner may hold in each suit, which say which
    /// short suits it has shown.
    pub(crate) most: [u8; 4],
    /// The fewest cards that partner may hold in each suit.
    pub(crate) least: [u8; 4],
    /// The covariances of partner's cards in the suits, in the same
    /// distribution as `length`.
    pub(crate) length_covariance: [[f64; 4]; 4],
    /// The least cards that the opponents on the left and on the right
    /// have shown in each suit.
    pub(crate) opponents: [[u8; 4]; 2],
    /// The suits in which partner has shown the ace, or a void.
    pub(crate) controls: [bool; 4],
    /// The suits in which partner has shown the ace.
    pub(crate) aces: [bool; 4],
    /// The suits in which partner has shown that it has no ace.
    pub(crate) no_aces: [bool; 4],
}

impl Told {
    /// Partner as the calls have `shown` the hands on the left, partner's,
    /// on the right and the seat's own tell it, to the seat holding `mine`.
    /// A hand whose last bid of the judgement's is `judged` has the mean and
    /// standard deviation of the points of the hands that make it
    /// (`compete::Situation::points`), in place of the whole range that the
    /// bid shows: they are partner's points as the auction's deals have
    /// them, the calls before it included.
    pub(crate) fn new(shown: &[(HandValuation, HandValuation); 4], judged: &[Option<(f64, f64)>; 3], mine: &HandValuation) -> Told {
        let left = 40.0 - f64::from(mine.hcp);
        let bounds = [points_shown(&shown[0]), points_shown(&shown[1]), points_shown(&shown[2])];
        // A card's points, 4 for an ace down to 1 for a jack, have a mean
        // over the unseen cards of what the seat does not hold over 39, and
        // a mean square of their squares, of which the pack holds 120.
        let queens: u8 = mine.queen_in_suit.sum();
        let jacks = mine.hcp - 4 * mine.aces - 3 * mine.kings - 2 * queens;
        let squares = 120.0 - f64::from(16 * u32::from(mine.aces) + 9 * u32::from(mine.kings) + 4 * u32::from(queens) + u32::from(jacks));
        let per_card = left / 39.0;
        let mut points = Normal::dealt(&[per_card], |_, _| squares / 39.0 - per_card * per_card);
        for (hand, range) in bounds.into_iter().enumerate() {
            points.restrict(hand, range, ANY_POINTS);
        }
        // The judged bids' points, and then the ranges again, which the
        // judged hands keep to but which moving the other hands may not.
        if judged.iter().any(Option::is_some) {
            for (hand, &points_of) in judged.iter().enumerate() {
                if let Some((mean, sd)) = points_of {
                    points.set(hand, mean, sd * sd);
                }
            }
            for (hand, range) in bounds.into_iter().enumerate() {
                points.restrict(hand, range, ANY_POINTS);
            }
        }
        let sd = points.covariance[1][1].max(0.0).sqrt();
        let spread = (2.0 / std::f64::consts::PI).sqrt() * sd;
        // The cards of each suit among the unseen 39, as a hand's 13 are
        // dealt from them.
        let share = Suit::ALL.map(|suit| f64::from(13 - mine.length[suit]) / 39.0);
        let mut lengths = Normal::dealt(&share, |k, l| share[k] * (if k == l { 1.0 } else { 0.0 } - share[l]));
        for (hand, (min, max)) in [&shown[0], &shown[1], &shown[2]].into_iter().enumerate() {
            for suit in Suit::ALL {
                lengths.restrict(4 * hand + suit as usize, (f64::from(min.length[suit]), f64::from(max.length[suit])), (0.0, 13.0));
            }
        }
        let (min, max) = &shown[1];
        Told {
            points: halves(points.mean[1].clamp(bounds[1].0, bounds[1].1).clamp(0.0, left)),
            spread,
            sd,
            weight: 1.0,
            length: Suit::ALL.map(|suit| lengths.mean[4 + suit as usize].clamp(f64::from(min.length[suit]), f64::from(max.length[suit]))),
            most: Suit::ALL.map(|suit| max.length[suit]),
            least: Suit::ALL.map(|suit| min.length[suit]),
            length_covariance: std::array::from_fn(|k| std::array::from_fn(|l| lengths.covariance[4 + k][4 + l])),
            opponents: [&shown[0], &shown[2]].map(|(min, _)| Suit::ALL.map(|suit| min.length[suit])),
            controls: Suit::ALL.map(|suit| min.first_round_control[suit] > 0),
            aces: Suit::ALL.map(|suit| min.ace_in_suit[suit] > 0),
            no_aces: Suit::ALL.map(|suit| max.ace_in_suit[suit] == 0),
        }
    }

    /// The chance that partner holds the ace of `suit` when the seat does
    /// not: 1 if partner has shown it and 0 if it has shown none there, and
    /// otherwise partner's points less 3 over the points that the seat does
    /// not hold less 9 ([`ACE_BASE`]), from 0 to 1.  The three hands that
    /// the seat cannot see share each ace it lacks, so their chances add up
    /// to 1, as they do for any base taken off each hand; partner's share
    /// of the missing points (no base) is too flat, since an ace is a lump
    /// of 4 points.  For the controls of a slam where partner has not shown
    /// them: an auction should find them with a convention before a slam,
    /// but interference can stop one.
    pub(crate) fn ace_chance(&self, mine: &HandValuation, suit: Suit) -> f64 {
        if self.aces[suit as usize] {
            1.0
        } else if self.no_aces[suit as usize] {
            0.0
        } else {
            let missing = 40.0 - f64::from(mine.hcp);
            ((self.points - ACE_BASE) / (missing - 3.0 * ACE_BASE).max(1.0)).clamp(0.0, 1.0)
        }
    }

    /// The same partner with `by` more points.
    pub(crate) fn plus(self, by: f64) -> Told {
        Told { points: halves((self.points + by).max(0.0)), ..self }
    }

    /// The lower or the upper half of partner's hands by points, for an
    /// invitation that partner accepts with the upper half: `spread` fewer
    /// or more points, at the middle of the half, and the standard deviation
    /// of a half of a normal, √(1 − 2/π) of the whole's.
    pub(crate) fn half(self, upper: bool) -> Told {
        let sd = self.sd * (1.0 - 2.0 / std::f64::consts::PI).sqrt();
        Told { sd, ..self.plus(if upper { self.spread } else { -self.spread }) }
    }

    /// Partner's shapes within what its calls have shown, each a [`Told`]
    /// with whole lengths and the share of partner's hands that have them
    /// as its weight: the normal distribution of partner's lengths
    /// (`length`, `length_covariance`) taken at each shape, the four lengths
    /// adding up to 13, with a twelfth added to each variance for the
    /// rounding to whole cards.  The likeliest shapes that make up all but
    /// a thousandth of the weight are kept.  Partner itself, if no shape
    /// is within its bounds.
    pub(crate) fn shapes(&self) -> Vec<Told> {
        // The first three suits' covariances fix the fourth's, which is what
        // the others leave of 13.
        let c: [[f64; 3]; 3] = std::array::from_fn(|k| std::array::from_fn(|l| self.length_covariance[k][l] + if k == l { 1.0 / 12.0 } else { 0.0 }));
        let det = c[0][0] * (c[1][1] * c[2][2] - c[1][2] * c[2][1]) - c[0][1] * (c[1][0] * c[2][2] - c[1][2] * c[2][0]) + c[0][2] * (c[1][0] * c[2][1] - c[1][1] * c[2][0]);
        let inverse: [[f64; 3]; 3] = std::array::from_fn(|k| {
            std::array::from_fn(|l| {
                // The cofactor of (l, k) over the determinant.
                let (r, s) = ([0, 1, 2].into_iter().filter(|&i| i != l).collect::<Vec<_>>(), [0, 1, 2].into_iter().filter(|&i| i != k).collect::<Vec<_>>());
                let minor = c[r[0]][s[0]] * c[r[1]][s[1]] - c[r[0]][s[1]] * c[r[1]][s[0]];
                if (k + l) % 2 == 0 { minor / det } else { -minor / det }
            })
        });
        let mut shapes: Vec<([u8; 4], f64)> = Vec::new();
        for a in self.least[0]..=self.most[0] {
            for b in self.least[1]..=self.most[1] {
                for c in self.least[2]..=self.most[2] {
                    let Some(d) = 13u8.checked_sub(a + b + c).filter(|d| (self.least[3]..=self.most[3]).contains(d)) else { continue };
                    let x = [a, b, c].map(f64::from);
                    let off: [f64; 3] = std::array::from_fn(|k| x[k] - self.length[k]);
                    let q: f64 = (0..3).flat_map(|k| (0..3).map(move |l| (k, l))).map(|(k, l)| off[k] * inverse[k][l] * off[l]).sum();
                    shapes.push(([a, b, c, d], (-q / 2.0).exp()));
                }
            }
        }
        let total: f64 = shapes.iter().map(|s| s.1).sum();
        if !(total > 0.0 && det > 0.0) {
            return vec![*self];
        }
        shapes.sort_by(|x, y| y.1.total_cmp(&x.1));
        let mut kept = 0.0;
        let count = shapes.iter().take_while(|s| {
            let more = kept < 0.999 * total;
            kept += s.1;
            more
        });
        let count = count.count();
        shapes.truncate(count);
        let kept: f64 = shapes.iter().map(|s| s.1).sum();
        shapes.into_iter().map(|(lengths, weight)| Told { length: lengths.map(f64::from), weight: self.weight * weight / kept, ..*self }).collect()
    }

    /// The trumps that the seat holding `mine` counts our side, or theirs
    /// if not `ours`, as having in `strain` (none at notrump).
    pub(crate) fn fit(&self, mine: &HandValuation, strain: Option<Suit>, ours: bool) -> Option<usize> {
        strain.map(|suit| {
            let our = (f64::from(mine.length[suit]) + self.length[suit as usize]).round() as usize;
            if ours { our } else { 13usize.saturating_sub(our) }
        })
    }
}

/// `x` to the nearest half.
pub(super) fn halves(x: f64) -> f64 {
    (2.0 * x).round() / 2.0
}

/// What the count for people takes off for a missing control, for the
/// contracts up to game and for slams: nothing up to game, where it does
/// not help (`ap_as_asp`), and for slams 1 if any first-round control is
/// missing, the ace of trumps too, as a key-card ask finds, and 1 for each
/// suit with no ace at notrump.  A control that partner has not shown
/// counts by the chance that partner holds it ([`Told::ace_chance`]), to
/// the half point.
pub(crate) const MISSING_CONTROL: [f64; 2] = [0.0, 1.0];

/// The points taken off each of the three hands that the seat cannot see
/// for the chance that partner holds an ace ([`Told::ace_chance`]): the
/// base that fits the test deals best (`ace_chance_on_the_deals`), where
/// the two hands hold 26 or more and partner's points are known.  By log
/// loss, 0.6161 a question, where a base of 0 (partner's share of the
/// missing points) gives 0.6429, 2 gives 0.6206 and 4 gives 0.6367, and the
/// chance by Bayes from partner's points, each normal as dealt, 0.6152;
/// each bin of the chance is within 0.04 of how often partner held it.
pub(crate) const ACE_BASE: f64 = 3.0;

/// The count for people of the declaring side in `strain` (`None` for
/// notrump), ours if `ours`, from the seat's hand `mine` and partner as
/// `told`, up to game or for a slam if `slam`.  At a suit of ours: the
/// seat's [`own_count`] (its suit high card points there, unrounded),
/// partner's points, the short suits that partner has shown at the rates
/// of the seat's own, less half of the seat's kings, queens and jacks in
/// them, and [`MISSING_CONTROL`]; up to game the side's [`SHAPE`], and for
/// a slam partner's trumps beyond two at [`SLAM_TRUMP`].  At notrump of ours, the two hands' high-card points less
/// [`MISSING_CONTROL`] for each suit with no ace.  When they declare, 40
/// less our high-card points, less a point for each trump of our stack in
/// their suit, and at a suit up to game their [`SHAPE`].  The trumps of the
/// two hands are counted by the lines, which go by the fit.
pub(crate) fn people_count(mine: &HandValuation, told: &Told, strain: Option<Suit>, ours: bool, slam: bool) -> f64 {
    people_count_with(mine, told, strain, ours, slam, SHAPE)
}

/// [`people_count`] with the shape at `shape` instead of [`SHAPE`], as the
/// fit of its weights asks it.
pub(crate) fn people_count_with(mine: &HandValuation, told: &Told, strain: Option<Suit>, ours: bool, slam: bool, shape: [Shape; 2]) -> f64 {
    let ours_points = f64::from(mine.hcp) + told.points;
    if ours {
        return people_parts_with(mine, told, strain, slam, shape).total();
    }
    let Some(trumps) = strain else {
        return 40.0 - ours_points;
    };
    let partner_trumps = told.length[trumps as usize].round() as u8;
    let stacked = stack(usize::from(mine.length[trumps]), usize::from(partner_trumps));
    if slam {
        return 40.0 - ours_points - stacked;
    }
    // Their trumps, in the hand that has shown more of them (or more
    // cards, the one that has bid), at least half.
    let shown = |least: &[u8; 4]| (least[trumps as usize], least.iter().sum::<u8>());
    let least = told.opponents.into_iter().max_by_key(shown).unwrap();
    let theirs = 13u8.saturating_sub(mine.length[trumps] + partner_trumps);
    let in_hand = least[trumps as usize].max(theirs.div_ceil(2));
    40.0 - ours_points - stacked + shape_points(shape[1], in_hand, told.fit(mine, strain, false))
}

/// What a hand's trumps beyond two add to the count up to game, less the
/// fit's trumps short of six ([`SHAPE`]).
fn shape_points(shape: Shape, trumps_in_hand: u8, fit: Option<usize>) -> f64 {
    let (beyond, short) = shape_parts(shape, trumps_in_hand, fit);
    beyond - short
}

/// The two parts of [`shape_points`]: what the trumps beyond two add, and
/// what the fit's trumps short of six take off.
fn shape_parts(Shape { trump, short_of_six }: Shape, trumps_in_hand: u8, fit: Option<usize>) -> (f64, f64) {
    let fit = fit.unwrap_or(8) as u8;
    (halves(trump * f64::from(trumps_in_hand.saturating_sub(2))), halves(short_of_six * f64::from(6u8.saturating_sub(fit))))
}

/// The parts of the count for people of our side ([`people_count`]): the
/// seat's own count, partner's points, partner's trumps (beyond two, and
/// the fit short of six), the short suits that partner has shown, and what
/// a missing control takes off, for the advice to say.
#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) struct PeopleParts {
    /// The seat's [`own_count`]: its suit high card points in the trump
    /// suit, or its high-card points at notrump.
    pub(crate) own: f64,
    /// Partner's points as told.
    pub(crate) partner: f64,
    /// What partner's trumps beyond two add.
    pub(crate) beyond_two: f64,
    /// What the fit's trumps short of six take off, up to game.
    pub(crate) short_of_six: f64,
    /// The short suits that partner has shown.
    pub(crate) short: f64,
    /// Less for missing controls, for a slam.
    pub(crate) controls: f64,
    /// Partner's trumps as told, and the side's fit, that `beyond_two` and
    /// `short_of_six` count.
    pub(crate) partner_trumps: u8,
    pub(crate) fit: u8,
}

impl PeopleParts {
    /// The count.
    pub(crate) fn total(&self) -> f64 {
        self.own + self.partner + self.beyond_two - self.short_of_six + self.short - self.controls
    }
}

/// The parts of the count for people of our side in `strain`, at [`SHAPE`].
pub(crate) fn people_parts(mine: &HandValuation, told: &Told, strain: Option<Suit>, slam: bool) -> PeopleParts {
    people_parts_with(mine, told, strain, slam, SHAPE)
}

/// [`people_parts`] with the shape at `shape`.
fn people_parts_with(mine: &HandValuation, told: &Told, strain: Option<Suit>, slam: bool, shape: [Shape; 2]) -> PeopleParts {
    let missing = MISSING_CONTROL[usize::from(slam)];
    let Some(trumps) = strain else {
        // The suits with no ace in either hand, each as likely as partner's
        // share of the points makes it where partner has not shown its aces.
        let no_ace: f64 = Suit::ALL.into_iter().filter(|&suit| mine.ace_in_suit[suit] == 0).map(|suit| 1.0 - told.ace_chance(mine, suit)).sum();
        return PeopleParts { own: f64::from(mine.hcp), partner: told.points, beyond_two: 0.0, short_of_six: 0.0, short: 0.0, controls: halves(missing * no_ace), partner_trumps: 0, fit: 0 };
    };
    let partner_trumps = told.length[trumps as usize].round() as u8;
    let shown: f64 = Suit::ALL
        .into_iter()
        .filter(|&suit| suit != trumps && told.most[suit as usize] <= 1)
        .map(|suit| {
            let honours = f64::from(mine.hcp_in_suit[suit]) - 4.0 * f64::from(mine.ace_in_suit[suit]);
            f64::from(short_halves(usize::from(partner_trumps), usize::from(told.most[suit as usize]))) / 2.0 - honours / 2.0
        })
        .sum();
    // Partner's trumps beyond two: a point each up to game, with the fit's
    // trumps short of six ([`SHAPE`]), and half a point each for a slam.
    let (beyond_two, short_of_six) = if slam {
        (halves(SLAM_TRUMP * f64::from(partner_trumps.saturating_sub(2))), 0.0)
    } else {
        shape_parts(shape[0], partner_trumps, told.fit(mine, strain, true))
    };
    // The chance that a first-round control is missing: the ace of trumps,
    // or a side suit with neither an ace nor a void in either hand, each of
    // partner's that it has not shown as likely as its share of the points
    // makes it (its unshown voids are not counted).
    let controlled = |suit: Suit| {
        let held = if suit == trumps { mine.ace_in_suit[suit] } else { mine.first_round_control[suit] };
        let shown = if suit == trumps { told.aces[suit as usize] } else { told.controls[suit as usize] };
        if held > 0 || shown { 1.0 } else { told.ace_chance(mine, suit) }
    };
    let any_missing = 1.0 - Suit::ALL.into_iter().map(controlled).product::<f64>();
    let fit = told.fit(mine, strain, true).unwrap_or(8) as u8;
    PeopleParts { own: own_count(mine, strain), partner: told.points, beyond_two, short_of_six, short: shown, controls: halves(missing * any_missing), partner_trumps, fit }
}

/// The threshold of the count for people for the declaring side, ours if
/// `ours`, with `fit` trumps (`None` at notrump) to take `tricks` tricks in
/// real play, the count at which it does half the time, and the width of
/// its normal curve ([`people_chance`]): `None` where it has none.
pub(crate) fn people_threshold(ours: bool, fit: Option<usize>, tricks: usize) -> Option<(f64, f64)> {
    match tricks {
        12 | 13 if ours => Some(slam_line(fit, tricks)),
        12 | 13 => None,
        _ => super::line(&TOLD, ours, fit, tricks).map(|(line, width, real)| (line + real, width)),
    }
}

/// The count at which a slam of `tricks` (12 or 13) in real play is made
/// half the time, with `fit` trumps (`None` at notrump), and the width of
/// its normal curve.
fn slam_line(fit: Option<usize>, tricks: usize) -> (f64, f64) {
    let beyond = fit.map_or(0.0, |fit| fit.saturating_sub(8) as f64);
    let kind = usize::from(fit.is_none());
    (SLAM_LINES[kind][tricks - 12] - beyond + real_play(fit), SLAM_WIDTHS[kind][tricks - 12])
}

/// The lines of the count for people for a small and a grand slam, at a
/// suit with eight trumps or fewer (one fewer for each trump beyond eight,
/// as the count for slams adds a point for each) and at notrump.  At a suit
/// they are 1½ higher than the 30 and 34 that were fitted before partner's
/// trumps beyond two were counted ([`SLAM_TRUMP`]); refitted with them, the
/// lines are 31.6 and 35.4 (`score_slam_count_with_partners_trumps`).
const SLAM_LINES: [[f64; 2]; 2] = [[31.5, 35.5], [30.0, 34.0]];

/// What each of partner's trumps beyond two adds to the count for people
/// for a slam at a suit: half of the point that it adds up to game
/// ([`SHAPE`]).  Freely fitted on the slam data it is worth 0.35 a trump
/// (by partner's mean length given what it has shown) beside the point for
/// each trump beyond eight and partner's shown short suits, and a whole
/// point loses (`score_slam_count_with_partners_trumps`: J 1.378 at ½ with
/// lines of 31½ and 35½, against 1.362 without, and 1.999 against 1.985
/// averaged over the redeals).
pub(crate) const SLAM_TRUMP: f64 = 0.5;

/// The variance of partner's points in a range of three whole points, each
/// as likely, as the slam data told them: 2/3.
const RANGE_VARIANCE: f64 = 2.0 / 3.0;

/// The widths of [`SLAM_LINES`], at a suit and at notrump.
const SLAM_WIDTHS: [[f64; 2]; 2] = [[3.75, 4.25], [3.0, 3.75]];

/// The chance that the declaring side, ours if `ours`, with `fit` trumps
/// (`None` at notrump) and the count for people `count`, takes `tricks`
/// tricks in real play: by the lines of [`TOLD`] up to eleven tricks at a
/// suit and nine at notrump, each width widened by `sd`, the standard
/// deviation of partner's points ([`Told::sd`]), as √(width² + sd²), and
/// by [`SLAM_LINES`] for twelve and thirteen, whose widths were fitted with
/// partner told in ranges of three points and so hold their variance
/// ([`RANGE_VARIANCE`]), which `sd`'s takes the place of.  `None` above
/// that, or for no tricks.
pub(crate) fn people_chance(ours: bool, fit: Option<usize>, tricks: usize, count: f64, sd: f64) -> Option<f64> {
    match tricks {
        12 | 13 => {
            let (line, width) = slam_line(fit, tricks);
            Some(normal((count - line) / (width * width - RANGE_VARIANCE + sd * sd).max(0.0).sqrt()))
        }
        _ => {
            let (line, width, real) = super::line(&TOLD, ours, fit, tricks)?;
            Some(normal((count - line - real) / width.hypot(sd)))
        }
    }
}

/// The line and the width of [`TOLD`] for `tricks`, double dummy, for the
/// tests that weigh the count for people's chances.
#[cfg(test)]
pub(crate) fn told_line(ours: bool, fit: Option<usize>, tricks: usize) -> Option<(f64, f64)> {
    super::line(&TOLD, ours, fit, tricks).map(|(line, width, _)| (line, width))
}

/// The lines of the count for people up to game, as [`super::WHOLE`]'s
/// are of the whole count, and the widths, fitted by maximum likelihood to
/// the questions of 2,000 training deals at the calls where the judgement
/// bids, with the chance as [`people_chance`] takes it opposite each of
/// partner's shapes ([`Told::shapes`]), averaged over them, and each width
/// widened by the standard deviation of partner's points (`fit_told_shapes`:
/// log loss 0.3415 a question on the test deals, 0.3406 ours and 0.3425
/// theirs, where dealing partner's hands gives 0.3439, and the lines fitted
/// by partner's mean shape with fixed widths 0.3488).  Each column's lines
/// rise with the tricks, as no more tricks may be likelier than fewer; those
/// below the fewest tricks that its questions reach are far below any
/// count, as the chances there are all but certain.
pub(super) const TOLD: Table = Table {
    suit: [
        [
            ([16.2, 18.8, 21.4, 24.0, 26.4, 28.9, 31.5, 33.3], 2.66),
            ([14.2, 16.5, 18.8, 21.6, 23.9, 26.1, 28.2, 30.2], 1.91),
            ([4.9, 12.2, 16.0, 18.8, 21.6, 24.0, 26.7, 29.6], 2.70),
            ([-18.6, -15.8, 14.4, 17.2, 20.2, 23.3, 25.4, 28.2], 2.40),
            ([-22.2, -20.5, 7.2, 12.4, 18.2, 21.4, 25.0, 28.1], 3.60),
        ],
        [
            ([14.7, 17.2, 19.8, 22.6, 25.3, 28.2, 31.1, 33.3], 2.99),
            ([13.4, 15.1, 17.0, 19.6, 21.6, 24.0, 26.4, 28.4], 1.96),
            ([7.3, 11.8, 14.2, 16.5, 19.8, 21.7, 24.0, 26.7], 2.96),
            ([-19.1, -18.4, 12.8, 15.0, 17.1, 20.8, 24.2, 27.3], 3.21),
            ([-21.9, -19.9, 10.2, 14.8, 17.8, 20.1, 22.3, 25.4], 3.57),
        ],
    ],
    notrump: [([14.7, 16.6, 18.4, 20.2, 22.0, 23.8], 2.86), ([14.7, 16.6, 18.3, 20.1, 21.9, 23.8], 2.77)],
};
