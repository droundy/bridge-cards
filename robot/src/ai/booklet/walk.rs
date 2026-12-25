//! Following a table from the first call: the auctions it describes, what
//! each call of them means, and the page each is on.

use crate::ai::advice::{describe, Feature};
use crate::ai::compete::{self, asking::Ask};
use crate::ai::cue;
use crate::ai::sayc::is_major;
use crate::ai::{bids_string, legal_bids, Convention, Fit, Forcing, ShapeRule};
use crate::Bid;
use bridge_deck::{HandValuation, Suit};
use display_as::{format_as, HTML};
use std::collections::{BTreeSet, HashMap, HashSet};
use wording::{or, Text};

/// Is the auction over?
pub(super) fn is_over(history: &[Bid]) -> bool {
    let n = history.len();
    n >= 4 && history[n - 3..].iter().all(|&b| b == Bid::Pass)
}

/// `history` followed by `call`.
pub(super) fn followed_by(history: &[Bid], call: Bid) -> Vec<Bid> {
    [history, &[call]].concat()
}

/// `history` from its first call that is not a pass.
pub(super) fn from_opening(history: &[Bid]) -> &[Bid] {
    let passes = history.iter().take_while(|&&b| b == Bid::Pass).count();
    &history[passes..]
}

/// What a call means: its name, what it says of itself, and the hands that
/// make it.
pub(super) struct Meaning {
    pub(super) name: &'static str,
    /// What it says of itself beyond its name, or nothing.
    pub(super) said: String,
    pub(super) forcing: Forcing,
    /// The ways a hand can fit.
    pub(super) fits: Vec<Fit>,
    /// Whether the judgement makes the call, with those hands that expect
    /// to gain by it.
    pub(super) judged: bool,
}

impl Meaning {
    /// What an entry of a table means.
    pub(super) fn of_entry(entry: &Convention) -> Self {
        let fits = match entry {
            Convention::Simple { min, max, .. } => vec![Fit::new(*min, *max)],
            Convention::Rule { fits, .. } => fits.clone(),
            _ => Vec::new(),
        };
        Meaning {
            name: entry.the_name(),
            said: entry.said().into_string(),
            forcing: entry.is_forcing(),
            fits,
            judged: false,
        }
    }
    /// Whether no hand fits, which is how a table says never to make a bid.
    pub(super) fn is_never_bid(&self) -> bool {
        !self.fits.is_empty() && self.fits.iter().all(|fit| fits_no_hand(&fit.min))
    }
    /// What this asks of a hand that makes it, for each way of fitting, or
    /// nothing when any hand fits.
    pub(super) fn features(&self) -> Vec<Vec<Feature>> {
        let fits: Vec<Vec<Feature>> = self.fits.iter().map(fit_features).collect();
        match fits.iter().any(|features| features.is_empty()) {
            true => Vec::new(),
            false => fits,
        }
    }
}

/// What says outright what a call after `history` shows, each with its
/// call: the entries of `table` by their place in it, in its order, and then
/// what the judgement makes of the calls that none of those describes
/// ([`judged`]).  Each of those goes on the end of `others` and is numbered
/// from the end of the table.  That leaves out the `Forced` and `Explore`
/// entries, and the judgement's natural bids and other conventions that may
/// come in any auction.
pub(super) fn described(
    table: &Convention,
    history: &[Bid],
    others: &mut Vec<Meaning>,
) -> Vec<(usize, Bid)> {
    let entries = table.entries();
    // The explanation shows how the same control exchange works in a minor
    // without repeating all its paths.  Likewise after opener's rebid over
    // Jacoby 2NT the booklet shows responder's first cues, and the
    // explanation the rest.
    let cueing = cue::active(table, history);
    let explained = cue::starting_fit(table, history).is_some_and(|trumps| !is_major(trumps))
        || cueing.is_some_and(|cue| cue.after_rebid);
    let asked = compete::answering(table, history);
    let mut bids = followed_by(history, Bid::Pass);
    let mut found = Vec::new();
    for bid in legal_bids(history) {
        *bids.last_mut().unwrap() = bid;
        let auction = bids_string(&bids);
        let before = found.len();
        for i in table.candidates(&bids, &auction) {
            let entry = &entries[i];
            if matches!(entry, Convention::Simple { .. } | Convention::Rule { .. })
                // The cue convention already explains passing a sign-off.
                && !entry.is_cue_pass()
                && entry.matches(&bids)
            {
                if entry.is_cue() && explained {
                    continue;
                }
                found.push((i, bid));
            }
        }
        // The explanation says too when a cue auction ends in an ask or a slam.
        if found.len() > before || cueing.is_some() {
            continue;
        }
        if let Some(other) = judged(table, asked, &bids) {
            found.push((entries.len() + others.len(), bid));
            others.push(other);
        }
    }
    found.sort_by_key(|&(i, _)| i);
    found
}

/// What the judgement makes of the last of `bids`, if a page shows it: an
/// answer to partner's ask, unless the ask's own row says its answers, a
/// convention of the judgement's whose auctions say where it may be made,
/// such as an ask over partner's weak two but not 4NT in any agreed suit, or
/// a direct major raise that invites game.
/// `asked` is partner's ask, if it is to be answered.
fn judged(table: &Convention, asked: Option<Ask>, bids: &[Bid]) -> Option<Meaning> {
    let (&bid, history) = bids.split_last()?;
    if let Some(ask) = asked {
        let (name, said, fits) = ask.in_booklet(ask.step_of(bid)?)?;
        return Some(Meaning { name, said: said.to_string(), forcing: Forcing::Passable, fits, judged: false });
    }
    // Few calls are in the auctions of such a convention, which is cheaper to
    // find out than what the judgement weighs a call by.
    let says_where = |entry: &Convention| entry.auctions().is_some_and(|auctions| !auctions.say_only_the_last_call());
    if table.judged_options().any(|(_, entry)| says_where(entry) && entry.matches(bids)) {
        if let Some((_, entry)) = table.judged_option(bids).filter(|(_, entry)| says_where(entry)) {
            return Some(Meaning { judged: true, ..Meaning::of_entry(entry) });
        }
    }
    if from_opening(history).len() != 2 {
        return None;
    }
    let trumps = cue::natural_raise(bids)?;
    let Some(Convention::Judging { situation, .. }) = table.refine(bids) else {
        return None;
    };
    // SAYC calls only the raise to three a limit raise.
    let name = if bid.level() == Some(2) { "Single raise" } else { "Limit raise" };
    situation.invites(bid).then(|| Meaning {
        name,
        said: format_as!(HTML, "Invites " Bid::Suit(4, trumps)).into_string(),
        forcing: Forcing::Passable,
        fits: Vec::new(),
        judged: true,
    })
}

/// An auction that the start of the auction leads to by calls the table
/// describes, where a player the table has nothing for passes once.
pub(super) struct Node {
    pub(super) history: Vec<Bid>,
    /// What describes the next call, each with its call: see [`described`].
    pub(super) described: Vec<(usize, Bid)>,
}

/// Every such auction, and what the judgement makes of the bids in them
/// that no entry describes ([`judged`]).
pub(super) fn walk(table: &Convention) -> (Vec<Node>, Vec<Meaning>) {
    let mut nodes = Vec::new();
    let mut others: Vec<Meaning> = Vec::new();
    let mut seen = HashSet::new();
    // Each auction to look at, and whether its last call is a pass that no
    // entry describes.
    let mut todo = vec![(Vec::new(), false)];
    while let Some((history, assumed)) = todo.pop() {
        if is_over(&history) || !seen.insert(bids_string(&history)) {
            continue;
        }
        let described = described(table, &history, &mut others);
        // Follow the judgement's asks to their answers, and direct major
        // raises, including the invitations that are answered by a cue bid.
        // Other natural invitations need no page.
        let has_continuation = |&&(i, bid): &&(usize, Bid)| {
            i.checked_sub(table.entries().len()).is_none_or(|i| others[i].forcing == Forcing::Forcing)
                || cue::natural_raise(&followed_by(&history, bid)).is_some()
        };
        let mut calls: Vec<Bid> = described
            .iter()
            .filter(has_continuation)
            .map(|&(_, bid)| bid)
            .collect();
        calls.sort();
        calls.dedup();
        if !assumed && !calls.contains(&Bid::Pass) {
            todo.push((followed_by(&history, Bid::Pass), true));
        }
        for call in calls {
            todo.push((followed_by(&history, call), false));
        }
        nodes.push(Node { history, described });
    }
    (nodes, others)
}

/// The opening bids, in groups that share their pages: the bids of one level
/// that the table gives the same name, such as the weak twos.
pub(super) struct Openings(pub(super) Vec<Vec<Bid>>);

impl Openings {
    pub(super) fn new(meanings: &Meanings, nodes: &[Node]) -> Self {
        let mut openers: Vec<&Node> = nodes
            .iter()
            .filter(|node| from_opening(&node.history).is_empty())
            .collect();
        openers.sort_by_key(|node| node.history.len());
        // Each bid goes by its name in the first seat that has one.
        let mut groups: Vec<((usize, &str), Vec<Bid>)> = Vec::new();
        for &(i, bid) in openers.iter().flat_map(|node| &node.described) {
            let (Bid::Suit(level, _) | Bid::NT(level)) = bid else {
                continue;
            };
            if groups.iter().any(|(_, bids)| bids.contains(&bid)) {
                continue;
            }
            let key = (level, meanings.entry(i).name);
            match groups.iter_mut().find(|(k, _)| *k == key) {
                Some((_, bids)) => bids.push(bid),
                None => groups.push((key, vec![bid])),
            }
        }
        let mut groups: Vec<Vec<Bid>> = groups.into_iter().map(|(_, bids)| bids).collect();
        for bids in groups.iter_mut() {
            bids.sort();
        }
        groups.sort_by_key(|bids| bids[0]);
        Openings(groups)
    }
    /// The group that an opening bid is in.
    pub(super) fn group(&self, bid: Bid) -> usize {
        self.0
            .iter()
            .position(|bids| bids.contains(&bid))
            .expect("an opening bid that no entry describes")
    }
}

/// The page that the next call of an auction is on.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(super) enum Stage {
    /// Nobody has bid.
    Opening,
    /// The next player's side opened with a bid of this group, and has had
    /// this many turns since, counting no more than `Stage::LATER`.
    Ours(usize, usize),
    /// The other side opened with a bid of this group, and the next player's
    /// side has had this many turns since it first did anything but pass.
    Theirs(usize, usize),
}

impl Stage {
    /// The turns from which a side's calls share a page.
    pub(super) const LATER: usize = 4;

    pub(super) fn of(history: &[Bid], openings: &Openings) -> Self {
        let calls = from_opening(history);
        let n = calls.len();
        if n == 0 {
            return Stage::Opening;
        }
        let group = openings.group(calls[0]);
        if n.is_multiple_of(2) {
            return Stage::Ours(group, (n / 2).min(Stage::LATER));
        }
        // The next player's side made every second call after the opening.
        let turns = match (1..n).step_by(2).find(|&i| calls[i] != Bid::Pass) {
            Some(first) => (n - first) / 2,
            None => 0,
        };
        Stage::Theirs(group, turns.min(2))
    }
    /// The page's title, and the same as part of an anchor.
    pub(super) fn title(self) -> (&'static str, &'static str) {
        match self {
            Stage::Opening => ("Opening bids", "bids"),
            Stage::Ours(_, 1) => ("Responses", "responses"),
            Stage::Ours(_, 2) => ("Opener's rebid", "opener-rebid"),
            Stage::Ours(_, 3) => ("Responder's rebid", "responder-rebid"),
            Stage::Theirs(_, 0) => ("Coming into the auction", "coming-in"),
            Stage::Theirs(_, 1) => ("Answering partner", "answering"),
            Stage::Ours(..) | Stage::Theirs(..) => ("Later calls", "later"),
        }
    }
    /// The chapter's title and anchor.
    pub(super) fn chapter(self, openings: &Openings) -> (Text, String) {
        let bids = |group: usize| or(openings.0[group].iter().copied());
        let slug = |group: usize| bids_string(&openings.0[group][..1]).to_lowercase();
        match self {
            Stage::Opening => (Text::from("Opening the bidding"), "opening".to_string()),
            Stage::Ours(group, _) => (
                Text::from("After opening") + bids(group),
                format!("opened-{}", slug(group)),
            ),
            Stage::Theirs(group, _) => (
                Text::from("When the opponents open") + bids(group),
                format!("over-{}", slug(group)),
            ),
        }
    }
}

/// What the calls of a table's auctions mean: for each call that something
/// describes, the first entry that does.  The entries are the table's own,
/// and after them what the judgement makes of other calls (see
/// [`described`]).
pub(super) struct Meanings {
    /// What each entry means, and then each call of the judgement's.
    pub(super) entries: Vec<Meaning>,
    /// The entry for the last call of each auction, by `bids_string`.
    pub(super) first: HashMap<String, usize>,
    /// For each entry, the first entry with the same name that says the
    /// same of itself.
    pub(super) alike: Vec<usize>,
}

impl Meanings {
    pub(super) fn new(table: &Convention, others: Vec<Meaning>, nodes: &[Node]) -> Self {
        let mut first = HashMap::new();
        for node in nodes {
            for &(i, bid) in &node.described {
                let auction = bids_string(&followed_by(&node.history, bid));
                first.entry(auction).or_insert(i);
            }
        }
        let mut entries: Vec<Meaning> = table.entries().iter().map(Meaning::of_entry).collect();
        entries.extend(others);
        let mut named: HashMap<(&str, &str), usize> = HashMap::new();
        let alike = entries
            .iter()
            .enumerate()
            .map(|(i, entry)| *named.entry((entry.name, &entry.said)).or_insert(i))
            .collect();
        Meanings {
            entries,
            first,
            alike,
        }
    }
    /// What the entry with this number means.
    pub(super) fn entry(&self, i: usize) -> &Meaning {
        &self.entries[i]
    }
    /// A number for what each call of `history` from the opening bid on
    /// means.  Two calls have the same number when their entries have one
    /// name and say the same of themselves.  It is zero for a call that no
    /// entry describes, and for the calls of the opponents of the player
    /// who is next to call, which are theirs to explain.
    pub(super) fn of(&self, history: &[Bid]) -> Vec<usize> {
        let n = history.len();
        let passes = n - from_opening(history).len();
        let meaning = |i: usize| match self.first.get(&bids_string(&history[..=i])) {
            Some(&entry) if (n - i).is_multiple_of(2) => self.alike[entry] + 1,
            _ => 0,
        };
        (passes..n).map(meaning).collect()
    }
    /// The name of one of those `meanings`, with what its entry says of
    /// itself when another of them has the same name.
    pub(super) fn name(&self, meaning: usize, meanings: &BTreeSet<usize>) -> String {
        let Some(entry) = meaning.checked_sub(1).map(|i| self.entry(i)) else {
            return "no agreement".to_string();
        };
        let shared = meanings.iter().any(|&other| {
            other != meaning && other > 0 && self.entry(other - 1).name == entry.name
        });
        let mut written = format_as!(HTML, entry.name).into_string();
        if shared && !entry.said.is_empty() {
            written += &format!(" ({})", entry.said);
        }
        written
    }
}

/// What one way of fitting a bid asks of a hand.
pub(super) fn fit_features(fit: &Fit) -> Vec<Feature> {
    let mut features = describe(&fit.min, &fit.max);
    let balanced = matches!(features.first(), Some(Feature::Shape(ShapeRule::Balanced)));
    features.extend(
        fit.shape
            .iter()
            .filter(|&&rule| !(balanced && rule == ShapeRule::Balanced))
            .map(|&rule| Feature::Shape(rule)),
    );
    features
}

/// Whether no hand has as many cards in each suit as `min` asks for, which
/// is how the table says never to make a bid.
pub(super) fn fits_no_hand(min: &HandValuation) -> bool {
    let cards = Suit::ALL.iter().map(|&suit| usize::from(min.length[suit]));
    cards.sum::<usize>() > 13
}
