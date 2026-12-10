//! Invitations: a bid below game that partner may raise to game.
//!
//! Where the judgement weighs a bid below game it used to score it as the
//! last contract, so that it never bid below game for fear of a game that
//! partner, who knows more of his own hand, might have bid.  Now a bid is
//! scored for each of partner's hands as what partner does with it: for the
//! hands with which partner raises, the score of the game, and for the rest,
//! that of the bid.  How partner answers is the only thing to settle, and
//! there are two ways, which [`Invites`] picks between:
//!
//! - **Median**: partner raises to game with a hand whose own part of the
//!   count in the strain is above that of the median of the hands that
//!   partner's calls have shown (or another quantile of them).  Nothing about
//!   the hands that make the bid is needed, so partner can work it out at the
//!   table.  Only an invitation is answered so
//!   ([`Situation::is_invitation`]), which the auction alone tells; the other
//!   bids are weighed and answered as without invitations.
//! - **Fixed**: partner answers with the judgement, weighing passing against
//!   raising, by IMPs, for the hands with which the bid is made
//!   ([`Situation::weigh_raises`]).  Which hands make the bid depends on how
//!   partner answers it, so the answers are found by iterating: start with
//!   no invitations, read each bid from the hands that make it, let partner
//!   answer by that, choose again, and go on until the choices stop moving.

use super::*;

/// How the judgement expects partner to answer a bid below game.
#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) enum Invites {
    /// Not at all: a bid is the last contract.
    Off,
    /// Partner raises to game with a hand above this quantile of the hands
    /// that partner's calls have shown, by its own part of the count.
    Median(f64),
    /// Partner answers by the judgement, for the hands that make the bid.
    Fixed,
}

impl Invites {
    /// The way set for this run by `JUDGED_INVITES`: `off`, `median`,
    /// `median:` and a quantile, or `fixed`.
    pub(crate) fn current() -> Invites {
        static CURRENT: OnceLock<Invites> = OnceLock::new();
        *CURRENT.get_or_init(|| match std::env::var("JUDGED_INVITES").as_deref() {
            Ok("median") => Invites::Median(0.5),
            Ok("fixed") => Invites::Fixed,
            Ok(other) if other.starts_with("median:") => Invites::Median(other[7..].parse().expect("a quantile")),
            _ => Invites::Off,
        })
    }
}

/// The game in the strain of `call`, if `call` is below it.
pub(super) fn game_after(call: Bid) -> Option<Bid> {
    let strain = trump(call);
    let level = game_tricks(strain) - 6;
    (call.level()? < level).then_some(match strain {
        Some(suit) => Bid::Suit(level, suit),
        None => Bid::NT(level),
    })
}

/// How partner answers each of our bids that are below game.
#[derive(Debug, Default)]
pub(super) struct Responses(HashMap<u64, Raise>);

impl Responses {
    /// How partner answers `call`, if it is an invitation.
    pub(super) fn get(&self, call: Bid) -> Option<&Raise> {
        self.0.get(&call_key(call))
    }
}

/// How partner answers one bid below game.
#[derive(Debug)]
pub(super) enum Raise {
    /// Partner bids `game` with a hand whose own part of the count in
    /// `strain` is more than `threshold`, and otherwise passes.
    Above { strain: Option<Suit>, threshold: f64, game: Bid },
    /// Partner's judgement.
    Partner(Partner),
}

impl Raise {
    /// The contract that is played when we bid `call` and partner holds
    /// `partner`.
    pub(super) fn contract(&self, call: Bid, partner: &HandValuation) -> Bid {
        match self {
            Raise::Above { strain, threshold, game } => {
                if own_part(partner, *strain) > *threshold {
                    *game
                } else {
                    call
                }
            }
            Raise::Partner(partner_judgement) => partner_judgement.answer(partner),
        }
    }
}

/// Partner's judgement of passing our bid, `standing`, against raising it
/// to each of `raises`, for the hands that make it.
#[derive(Debug)]
pub(super) struct Partner {
    standing: Bid,
    raises: Vec<Bid>,
    doubling: bool,
    /// The hands that make the bid, with those that count alike together.
    samples: Vec<(Sample, f64)>,
    /// What partner does with a hand, by its own part of the count in
    /// eighths and its length in the strain.
    answers: Mutex<HashMap<(i64, u8), Bid>>,
}

impl Partner {
    /// The contract that partner leaves with `hand`: the call of the most
    /// expected IMPs, passing if none gains.
    fn answer(&self, hand: &HandValuation) -> Bid {
        let strain = trump(self.standing);
        let own = own_part(hand, strain);
        let length = strain.map_or(0, |suit| hand.length[suit]);
        let key = ((8.0 * own).round() as i64, length);
        if let Some(&answer) = self.answers.lock().unwrap().get(&key) {
            return answer;
        }
        let weighed = weigh_response(self.standing, &self.raises, self.doubling, own, length, &self.samples);
        let mut best = &weighed[0];
        for w in &weighed[1..] {
            if w.score > best.score {
                best = w;
            }
        }
        let answer = if best.call == Bid::Pass { self.standing } else { best.call };
        self.answers.lock().unwrap().insert(key, answer);
        answer
    }
}

impl Situation {
    /// How partner answers the bids below game that we weigh, when the hands
    /// that make each are as in `chosen`, the call that the judgement makes
    /// with each of the seat's hands in the auction's deals.
    pub(super) fn partner_responses(&self, chosen: &[Bid]) -> Responses {
        let doubling = self.opponents_have_shown_strength();
        let mut responses = HashMap::new();
        for &call in &self.calls {
            let Some(game) = game_after(call) else { continue };
            let level = call.level().unwrap();
            let raises: Vec<Bid> = (level + 1..=game.level().unwrap())
                .map(|level| match trump(call) {
                    Some(suit) => Bid::Suit(level, suit),
                    None => Bid::NT(level),
                })
                .collect();
            // Hands that count alike answer alike.
            let mut samples: HashMap<(i64, u8), (Sample, f64)> = HashMap::new();
            let all = self.samples_from(chosen, call);
            let share = 1.0 / all.len() as f64;
            for sample in all {
                samples.entry(((8.0 * sample.own).round() as i64, sample.length)).or_insert((sample, 0.0)).1 += share;
            }
            let samples = samples.into_values().collect();
            let partner = Partner { standing: call, raises, doubling, samples, answers: Mutex::default() };
            responses.insert(call_key(call), Raise::Partner(partner));
        }
        Responses(responses)
    }

    /// Whether our bid `call`, below game, invites partner: there was a
    /// cheaper way to play in its strain, either passing a contract that is
    /// ours in that strain already, or bidding the strain a level lower.  A
    /// bid with neither is the only way to compete there, and says nothing of
    /// game.
    pub(super) fn is_invitation(&self, call: Bid) -> bool {
        let (Some(_), Some(level)) = (game_after(call), call.level()) else { return false };
        let raises = self.ours && self.passable && trump(self.standing) == trump(call);
        let jumps = level > 1
            && match call {
                Bid::Suit(_, suit) => Bid::Suit(level - 1, suit) > self.standing,
                _ => Bid::NT(level - 1) > self.standing,
            };
        // EXPERIMENT: which jumps count: all, none, or those in notrump or
        // in a strain that our side has bid.
        let counted = match std::env::var("JUDGED_JUMPS").as_deref() {
            Ok("none") => false,
            Ok("known") => trump(call).is_none_or(|suit| self.bid_by_us[suit as usize]),
            _ => true,
        };
        raises || (jumps && counted)
    }

    /// Partner answers each invitation by raising to game with a hand above
    /// the `quantile` of the hands that partner's calls have shown, by their
    /// own parts in the strain.
    pub(super) fn median_responses(&self, quantile: f64) -> Responses {
        let partners = &self.public().partners;
        let mut thresholds: [Option<Option<f64>>; 5] = Default::default();
        let mut responses = HashMap::new();
        for &call in self.calls.iter().filter(|&&call| self.is_invitation(call)) {
            let Some(game) = game_after(call) else { continue };
            let strain = trump(call);
            let threshold = *thresholds[strain.map_or(4, |suit| suit as usize)].get_or_insert_with(|| {
                let mut own: Vec<f64> = partners.iter().map(|p| own_part(p, strain)).collect();
                own.sort_by(f64::total_cmp);
                (!own.is_empty()).then(|| own[((quantile * own.len() as f64) as usize).min(own.len() - 1)])
            });
            if let Some(threshold) = threshold {
                responses.insert(call_key(call), Raise::Above { strain, threshold, game });
            }
        }
        Responses(responses)
    }

    /// The threshold and game with which partner answers `call`, our bid,
    /// when the answer is by the median.
    pub(super) fn median_answer(&self, call: Bid) -> Option<(Option<Suit>, f64, Bid)> {
        if !matches!(self.invites, Invites::Median(_)) {
            return None;
        }
        match self.settled().responses.get(call)? {
            Raise::Above { strain, threshold, game } => Some((*strain, *threshold, *game)),
            Raise::Partner(_) => None,
        }
    }

    /// [`Situation::weigh_raises`] when partner answers by the median: the
    /// seat, holding `mine`, raises to `game` with a hand above `threshold`
    /// in its own part of the count in `strain`, and otherwise passes.
    pub(super) fn weigh_median(&self, mine: &HandValuation, strain: Option<Suit>, threshold: f64, game: Bid) -> Vec<Weighed> {
        let above = own_part(mine, strain) > threshold;
        self.calls
            .iter()
            .filter(|&&call| call == Bid::Pass || trump(call) == strain)
            .map(|&call| {
                let mut w = Weighed::new(call, if call == Bid::Pass { self.standing } else { call });
                w.score = match call {
                    Bid::Pass => 0.0,
                    call if call == game && above => 1.0,
                    _ => -1.0,
                };
                w
            })
            .collect()
    }
}
