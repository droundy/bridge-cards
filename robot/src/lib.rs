#[cfg(any(test, feature = "benchmarks"))]
pub use ai::{EnsemblePlay, PlayAI, PlayoutPlay};
pub use ai::{booklet, choose_play, has_play_model, legal_bids, BiddingSystem, Booklet, BridgeAi, Convention};
use bridge_deck::{Card, Cards};
use display_as::{with_template, DisplayAs, HTML, UTF8};
use serde::{Deserialize, Serialize};

mod ai;
pub use ai::{datagen, knowledge, points_formula};
mod compare;
pub use compare::{Comparison, Persona};
pub mod page;
#[cfg(feature = "benchmarks")]
pub mod benches;
#[cfg(any(test, feature = "benchmarks"))]
mod situations;
mod utils;
mod vulnerability;
pub use vulnerability::{dealer_of_board, Vulnerability, Vulnerable};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum Bid {
    Pass,
    Double,
    Redouble,
    Suit(usize, bridge_deck::Suit),
    NT(usize),
}
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub enum Action {
    Redeal,
    Bid(Seat, Bid),
    Play(Seat, Card),
    Name(String),
    ToggleCountForMe,
    /// Choose the bidding system, before the first bid.
    SetSystem(BiddingSystem),
    /// Choose which persona the robot at a seat is, by name.  The page writes
    /// this one itself (`choose_persona` in abridge's `player-page.html`),
    /// since one list of choices serves every seat.
    ChoosePersona(Seat, String),
    /// Say something to the others at the table.
    Chat(String),
    /// Declarer claims the rest of the tricks, which shows every hand to the
    /// defenders; the play goes on, by hand or by `ActForMe`.
    Claim,
    /// Have the robot make the player's calls until the auction is over, or
    /// play their cards (and their dummy's) until the hand is over; or stop.
    ActForMe(bool),
}
#[with_template(r#" onclick="send_message('"# serde_json::to_string(self).unwrap() r#"')""#)]
impl DisplayAs<HTML> for Action {}

/// The order of calls: pass, double and redouble, and then the contracts
/// from 1♣ up to 7NT, by level and, at each level, from clubs up to notrump.
/// A contract may follow only those below it.
impl Ord for Bid {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        self.order().cmp(&other.order())
    }
}

impl PartialOrd for Bid {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

/// Whether `bid` may follow the auction `history`, ignoring whose turn it
/// is.  Both the server and the robot use this, so they never disagree.
pub fn bid_follows(history: &[Bid], bid: Bid) -> bool {
    let n = history.len();
    match bid {
        Bid::Pass => true,
        // A double needs a contract by the opponents, and a redouble their
        // double, either just made or followed by two passes.
        Bid::Double | Bid::Redouble => {
            let doubles = |b: Bid| {
                if bid == Bid::Double {
                    b.is_contract()
                } else {
                    b == Bid::Double
                }
            };
            (n >= 1 && doubles(history[n - 1]))
                || (n >= 3 && history[n - 2..] == [Bid::Pass, Bid::Pass] && doubles(history[n - 3]))
        }
        Bid::Suit(level, _) | Bid::NT(level) if !(1..=7).contains(&level) => false,
        _ => {
            if let Some(hb) = history.iter().rev().find(|x| x.is_contract()) {
                bid > *hb
            } else {
                true
            }
        }
    }
}

#[test]
fn bid_levels() {
    assert!(Bid::NT(1).is_contract());
    assert_eq!(Some(1), Bid::NT(1).level());
    assert_eq!(Some(3), Bid::NT(3).level());
}

/// The calls that can be made are in the order of their `index`, and every
/// call has one place in the order, even a contract that cannot be made.
#[test]
fn calls_are_in_one_order() {
    use bridge_deck::Suit::*;
    use Bid::*;
    let calls: Vec<Bid> = (0..Bid::CALLS).map(Bid::from_index).collect();
    assert_eq!([Pass, Double, Redouble, Suit(1, Clubs)], calls[..4]);
    assert_eq!([Suit(1, Spades), NT(1), Suit(2, Clubs)], calls[6..9]);
    assert_eq!(Some(&NT(7)), calls.last());
    for (i, &call) in calls.iter().enumerate() {
        assert_eq!(i, call.index());
    }
    assert!(calls.windows(2).all(|pair| pair[0] < pair[1]));
    let mut odd = [NT(8), Suit(0, Clubs), Pass, NT(0), Suit(8, Clubs), NT(7)];
    odd.sort();
    assert_eq!(
        [Pass, Suit(0, Clubs), NT(0), NT(7), Suit(8, Clubs), NT(8)],
        odd
    );
    let all = [&calls[..], &odd[..]].concat();
    for a in &all {
        for b in &all {
            assert_eq!(a == b, a.cmp(b).is_eq(), "{a:?} and {b:?}");
            assert_eq!(a.cmp(b), b.cmp(a).reverse(), "{a:?} and {b:?}");
            assert_eq!(Some(a.cmp(b)), a.partial_cmp(b), "{a:?} and {b:?}");
        }
    }
}

#[test]
fn bids_go_from_one_to_seven() {
    use bridge_deck::Suit::Clubs;
    // South deals board 3.
    let game = GameState::<()>::on_board(3);
    assert!(game.bid_is_legal(Seat::South, Bid::Suit(1, Clubs)));
    assert!(game.bid_is_legal(Seat::South, Bid::Suit(7, Clubs)));
    assert!(!game.bid_is_legal(Seat::South, Bid::Suit(8, Clubs)));
    assert!(!game.bid_is_legal(Seat::South, Bid::NT(0)));
}

#[with_template("[%" "%]" "bid.html")]
impl<'a> DisplayAs<HTML> for Bid {}

impl DisplayAs<UTF8> for Bid {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> Result<(), std::fmt::Error> {
        match self {
            Bid::Pass => f.write_str("Pass"),
            Bid::Double => f.write_str("X"),
            Bid::Redouble => f.write_str("XX"),
            Bid::Suit(level, suit) => write!(f, "{}{}", level, suit.unicode()),
            Bid::NT(level) => write!(f, "{}NT", level),
        }
    }
}

/// A bid as `wording::Markup`, so that it goes into sentences.  It is not a
/// noun, so it is always singular.
impl wording::Markup for Bid {
    /// Only the suit is coloured, as in "2<span class="hearts">♥</span>", as
    /// the suits of an auction are everywhere in the booklet and the advice.
    fn html(&self, form: wording::Form, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        match self {
            Bid::Suit(level, suit) => {
                write!(f, "{}", level)?;
                wording::Markup::html(suit, form, f)
            }
            bid => <Bid as DisplayAs<HTML>>::fmt(bid, f),
        }
    }
    fn utf8(&self, _: wording::Form, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        <Bid as DisplayAs<UTF8>>::fmt(self, f)
    }
    fn latex(&self, form: wording::Form, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        match self {
            Bid::Suit(level, suit) => {
                write!(f, "{}", level)?;
                wording::Markup::latex(suit, form, f)
            }
            bid => wording::Markup::utf8(bid, form, f),
        }
    }
}

wording::markup!(Bid);

impl Bid {
    pub fn level(self) -> Option<usize> {
        match self {
            Bid::Suit(l, _) => Some(l),
            Bid::NT(l) => Some(l),
            _ => None,
        }
    }

    pub fn is_contract(self) -> bool {
        self.level().is_some()
    }

    pub fn same_suit(self, other: Bid) -> bool {
        match (self, other) {
            (Bid::Suit(_, me), Bid::Suit(_, she)) => me == she,
            (Bid::NT(_), Bid::NT(_)) => true,
            _ => false,
        }
    }

    /// How many calls can be made: pass, double, redouble and the 35
    /// contracts.
    pub(crate) const CALLS: usize = 38;

    /// The call's level, which a pass, a double and a redouble do not have,
    /// and its place among the calls of the same level: 0, 1 and 2 for a
    /// pass, a double and a redouble, and for a contract from 0 in clubs up
    /// to 4 in notrump.  Calls are ordered by these, which gives a place even
    /// to a contract below one or above seven, though it cannot be made.
    fn order(self) -> (Option<usize>, usize) {
        let place = match self {
            Bid::Pass => 0,
            Bid::Double => 1,
            Bid::Redouble => 2,
            Bid::Suit(_, suit) => suit as usize,
            Bid::NT(_) => 4,
        };
        (self.level(), place)
    }

    /// Where the call comes among the calls that can be made, in order, from
    /// 0 for a pass up to 37 for 7NT, so that a set of calls can be a bit
    /// for each.  The call must be one that can be made: a contract below
    /// one or above seven has no place.
    pub(crate) fn index(self) -> usize {
        match self.order() {
            (None, place) => place,
            (Some(level), place) => 3 + 5 * (level - 1) + place,
        }
    }

    /// The contract at `level` in `strain`, which is `None` for notrump.
    pub(crate) fn contract(level: usize, strain: Option<bridge_deck::Suit>) -> Bid {
        strain.map_or(Bid::NT(level), |suit| Bid::Suit(level, suit))
    }

    /// The call whose `index` is `index`, which is less than `Bid::CALLS`.
    pub(crate) fn from_index(index: usize) -> Bid {
        match index {
            0 => Bid::Pass,
            1 => Bid::Double,
            2 => Bid::Redouble,
            _ => {
                let level = (index - 3) / 5 + 1;
                match (index - 3) % 5 {
                    4 => Bid::NT(level),
                    suit => Bid::Suit(level, bridge_deck::Suit::ALL[suit]),
                }
            }
        }
    }
}

#[derive(Debug, Default, Clone, PartialEq, Eq, PartialOrd, Ord, Serialize, Deserialize)]
pub enum PlayerName {
    #[default]
    None,
    Human(String),
    Robot(String),
}

impl PlayerName {
    pub fn not_human(&self) -> bool {
        !matches!(self, PlayerName::Human(_))
    }

    /// Whether this is a robot's name.
    pub fn is_robot(&self) -> bool {
        matches!(self, PlayerName::Robot(_))
    }

    /// The persona that a robot is, when its name is one's.
    pub fn persona(&self) -> Option<&'static Persona> {
        match self {
            PlayerName::Robot(name) => Persona::named(name).ok(),
            _ => None,
        }
    }

    /// The name of a human player.
    pub fn human_name(&self) -> Option<&str> {
        match self {
            PlayerName::Human(name) => Some(name),
            _ => None,
        }
    }

    /// A name short enough to head a column: a person's first word, or a
    /// robot's name without the word that says how they bid ("Dana").
    pub fn short_name(&self) -> Option<&str> {
        match self {
            PlayerName::Human(name) => name.split_whitespace().next(),
            PlayerName::Robot(name) => Some(self.persona().map_or(name.as_str(), |persona| persona.first_name())),
            PlayerName::None => None,
        }
    }
}

/// How long a message may be, in characters.
pub const CHAT_LENGTH: usize = 200;

#[derive(Debug, Serialize, Deserialize)]
pub struct GameState<C> {
    pub names: Seated<PlayerName>,
    #[serde(skip)]
    pub connections: Seated<Option<C>>,
    #[serde(skip)]
    pub ai: Option<C>,
    pub hands: Seated<Cards>,
    pub original_hands: Seated<Cards>,

    pub count_for_me: Seated<bool>,

    pub hand_done: bool,
    /// Whether declarer has claimed the rest of the tricks, which shows
    /// every hand to the defenders while the play goes on.
    #[serde(default)]
    pub claimed: bool,

    /// The number of the board, which fixes the dealer and who is
    /// vulnerable (see [`Vulnerability::of_board`]).  Games saved before
    /// boards were numbered are on board 1, where nobody is vulnerable.
    #[serde(default = "first_board")]
    pub board: u32,
    pub dealer: Seat,
    pub bids: Vec<Bid>,

    pub lead: Option<Seat>,
    pub played: Vec<Card>,
    pub ns_tricks: usize,
    pub ew_tricks: usize,
    /// For each seat, every card of the suits that seat has shown out of by
    /// not following suit.  The robot deals that seat none of them.
    #[serde(default = "no_cards")]
    pub shown_out: Seated<Cards>,
    /// The tricks played so far, before any that is still being played:
    /// who led each, and its cards in the order they were played, which is
    /// what a player who remembers the play knows.  Games saved before this
    /// was kept have none.
    #[serde(default)]
    pub tricks: Vec<(Seat, [Card; 4])>,

    #[serde(skip)]
    pub last_action: Option<std::time::Instant>,
    /// How many times the server has asked the robot what to do at this
    /// table.  The robot sends the number back with its answer, so that the
    /// server can ignore an answer to an earlier question: the same position
    /// asked about again, or the deal before a redeal.
    #[serde(default)]
    pub robot_asked: u64,

    /// The bidding system the robots play and the bid descriptions explain.
    #[serde(default)]
    pub system: BiddingSystem,

    /// For each seat, the seat whose calls describe the hand it holds, when
    /// the hands have been moved since the auction, as training's mirrored
    /// games move the defenders'; `None` when every seat holds the hand it
    /// bid with.  Only the play model reads it.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub hands_called_by: Option<Seated<Seat>>,

    /// How many of the calls at the start of `bids` show what they mean to
    /// the play model, when the rest were made up only so that the auction
    /// ends in a contract that nobody bid; `None` when they all do.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub known_calls: Option<usize>,
    /// The persona at each seat, once the players have chosen one for any
    /// seat, starting from the robots' cast: the robot at a seat is that
    /// persona whenever a robot sits there, until they choose again, through
    /// a new cast.  The robots play as the seats' names say, so they are not
    /// told.
    #[serde(skip)]
    pub chosen_personas: Option<Seated<&'static Persona>>,
}

/// The number of the first board.
fn first_board() -> u32 {
    1
}

/// No cards at any seat.
fn no_cards() -> Seated<Cards> {
    Seated::new([Cards::EMPTY; 4])
}

impl<C> Default for GameState<C> {
    fn default() -> Self {
        Self::new()
    }
}

impl<C> GameState<C> {
    /// A new game, dealt on a board chosen at random, so that a short visit
    /// is not always when nobody is vulnerable.
    pub fn new() -> GameState<C> {
        use rand::Rng;
        Self::on_board(rand::thread_rng().gen_range(1..=16))
    }

    /// A new game on board `board`, which is dealt by that board's dealer.
    pub fn on_board(board: u32) -> GameState<C> {
        let mut deck = Cards::ALL;
        let north = deck.pick(13).unwrap();
        let south = deck.pick(13).unwrap();
        let east = deck.pick(13).unwrap();
        let west = deck;
        GameState {
            connections: Default::default(),
            ai: Default::default(),
            names: [
                PlayerName::None,
                PlayerName::None,
                PlayerName::None,
                PlayerName::None,
            ]
            .into(),
            hands: [south, west, north, east].into(),
            original_hands: [south, west, north, east].into(),
            count_for_me: [false, false, false, false].into(),
            hand_done: false,
            claimed: false,
            board,
            dealer: dealer_of_board(board),
            bids: Vec::new(),
            lead: None,
            played: Vec::new(),
            ns_tricks: 0,
            ew_tricks: 0,
            shown_out: no_cards(),
            tricks: Vec::new(),
            last_action: Some(std::time::Instant::now()),
            robot_asked: 0,
            system: BiddingSystem::default(),
            hands_called_by: None,
            known_calls: None,
            chosen_personas: None,
        }
    }

    /// Who is vulnerable on this board.
    pub fn vulnerability(&self) -> Vulnerability {
        Vulnerability::of_board(self.board)
    }

    /// Who is vulnerable on this board, by side of the auction.
    pub fn vulnerable(&self) -> Vulnerable {
        Vulnerable::on(self.vulnerability(), self.dealer)
    }

    /// The table that this game's system bids by on this board, whose
    /// judgement scores contracts by its vulnerability.
    pub(crate) fn table(&self) -> &'static std::sync::Arc<Convention> {
        self.system.table_at(self.vulnerable())
    }

    /// The calls whose meanings the play model may read (see
    /// [`GameState::known_calls`]).
    pub fn known_bids(&self) -> &[Bid] {
        &self.bids[..self.known_calls.unwrap_or(self.bids.len()).min(self.bids.len())]
    }

    /// The seat whose calls describe the hand that `seat` holds.
    pub fn hand_called_by(&self, seat: Seat) -> Seat {
        self.hands_called_by.map_or(seat, |callers| callers[seat])
    }

    /// The seat that holds the hand that the calls of `caller` describe.
    pub fn hand_of_caller(&self, caller: Seat) -> Seat {
        (0..4).map(Seat::from).find(|&seat| self.hand_called_by(seat) == caller).unwrap_or(caller)
    }

    /// A copy of the game without its players or connections, for a robot
    /// to try plays on.
    pub fn without_connections(&self) -> GameState<()> {
        GameState {
            names: Default::default(),
            connections: Default::default(),
            ai: None,
            hands: self.hands,
            original_hands: self.original_hands,
            count_for_me: Default::default(),
            hand_done: self.hand_done,
            claimed: self.claimed,
            board: self.board,
            dealer: self.dealer,
            bids: self.bids.clone(),
            lead: self.lead,
            played: self.played.clone(),
            ns_tricks: self.ns_tricks,
            ew_tricks: self.ew_tricks,
            shown_out: self.shown_out,
            tricks: self.tricks.clone(),
            last_action: None,
            robot_asked: self.robot_asked,
            system: self.system,
            hands_called_by: self.hands_called_by,
            known_calls: self.known_calls,
            chosen_personas: self.chosen_personas,
        }
    }

    /// The suit high card points of `cards`, the hand of `seat`, as "14 SHCP
    /// in ♥", in the suit its side most likely plays in: the trumps once its
    /// side has the contract in a suit, and otherwise its longest suit (a
    /// major, or the higher, of two as long).
    pub fn shcp_text(&self, seat: Seat, cards: Cards) -> display_as::FormattedString<HTML> {
        let values = cards.values();
        let ours = self.find_declarer().is_some_and(|declarer| declarer == seat || declarer == seat.next().next());
        let suit = self.trump().filter(|_| ours).unwrap_or_else(|| {
            bridge_deck::Suit::ALL.into_iter().max_by_key(|&suit| (values.length[suit], suit as u8)).unwrap()
        });
        display_as::format_as!(HTML, values.shcp_in[suit] " SHCP in " suit)
    }

    /// The trump suit of the contract, if there is one.
    pub fn trump(&self) -> Option<bridge_deck::Suit> {
        match self.highest_contract_bid() {
            Some(Bid::Suit(_, trump)) => Some(trump),
            _ => None,
        }
    }

    /// How many tricks are still to be finished.
    pub fn tricks_left(&self) -> usize {
        self.hands.iter().map(|hand| hand.len()).max().unwrap()
    }

    /// Which of the bids `seat` made, by their places in the auction.
    pub fn calls_of(&self, seat: Seat) -> Vec<usize> {
        (0..self.bids.len()).filter(|&i| self.dealer + i == seat).collect()
    }

    /// Switch to another bidding system.  Players should do this only before
    /// the first bid.
    pub fn set_system(&mut self, system: BiddingSystem) {
        self.system = system;
    }

    pub fn randomseat(&self) -> Option<Seat> {
        use rand::Rng;
        let mut rng = rand::thread_rng();
        for _ in 0..30 {
            let seat: Seat = rng.gen::<usize>().into();
            if self.connections[seat].is_none() {
                return Some(seat);
            }
        }
        None
    }
    fn starting(&self) -> Option<bridge_solver::Starting> {
        let lead = self.lead?;
        let playing = self.turn()?;
        let mut unknown = self.hands[Seat::South]
            + self.hands[Seat::North]
            + self.hands[Seat::East]
            + self.hands[Seat::West];
        let mut hands = [Cards::EMPTY, Cards::EMPTY, Cards::EMPTY, Cards::EMPTY];
        // The solver's hands start with the leader of the trick.
        let place = |seat: Seat| seat - lead;
        unknown -= self.hands[playing];
        hands[place(playing)] = self.hands[playing];
        if self.played.len() < 4 {
            for (i, c) in self.played.iter().cloned().enumerate() {
                hands[i] += Cards::singleton(c);
                unknown -= Cards::singleton(c);
            }
        }
        bridge_solver::Starting { hands, unknown }.check();
        if let Some(dummy) = self.dummy() {
            hands[place(dummy)] += self.hands[dummy];
            unknown -= self.hands[dummy];
            // Two hands are hidden.  What is left of a suit that one of them
            // has shown out of is all in the other.
            let hidden: Vec<Seat> = (1..4)
                .map(|n| dummy + n)
                .filter(|&seat| seat != playing)
                .collect();
            for (void, other) in [(hidden[0], hidden[1]), (hidden[1], hidden[0])] {
                let rest = unknown & self.shown_out[void];
                hands[place(other)] += rest;
                unknown -= rest;
            }
            // What a robot's opening lead shows places the higher cards of
            // its suit (see `lead_facts`); a person may not keep the
            // conventions, so their lead places nothing.
            let lead = crate::ai::opening_lead::lead_facts(self).filter(|lead| self.names[lead.leader].not_human());
            if let Some(lead) = lead {
                if let Some(i) = hidden.iter().position(|&seat| seat == lead.leader) {
                    use crate::ai::opening_lead::LeadShows;
                    let (leader, other) = (place(lead.leader), place(hidden[1 - i]));
                    let above = unknown & Cards::higher_than(lead.card);
                    let gone = self.original_hands[lead.leader] - self.hands[lead.leader];
                    let need = match lead.shows {
                        LeadShows::Highest => 0,
                        LeadShows::FourthBest => 3usize.saturating_sub((gone & Cards::higher_than(lead.card)).len()),
                    };
                    let to = if need == 0 {
                        Some(other)
                    } else if need >= above.len() {
                        Some(leader)
                    } else {
                        None
                    };
                    // A robot's lead need not keep the conventions either
                    // (its leads are not made by them), and when what it
                    // would show is more than the hand holds, it shows
                    // nothing.
                    let holds = bridge_solver::Starting { hands, unknown }.tricks_remaining();
                    if let Some(to) = to.filter(|&to| hands[to].len() + above.len() <= holds) {
                        hands[to] += above;
                        unknown -= above;
                    }
                }
            }
            Some(bridge_solver::Starting { hands, unknown })
        } else {
            Some(bridge_solver::Starting { hands, unknown })
        }
    }
    pub fn bid_convention(&self, bids: &[Bid]) -> Option<impl DisplayAs<HTML>> {
        self.table().refine(bids).map(|c| c.description())
    }
    pub fn bid_convention2(&self, bid: Bid, oldbids: &[Bid]) -> Option<impl DisplayAs<HTML>> {
        self.table().refine2(bid, oldbids).map(|c| c.description())
    }
    /// Advice for `seat` on its next bid, when it is that seat's turn to bid.
    pub fn bidding_advice(&self, seat: Seat) -> Option<impl DisplayAs<HTML>> {
        if self.bidder() != Some(seat) {
            return None;
        }
        Some(self.table().advice(&self.bids, self.hands[seat]))
    }
    /// Notes that something just happened at this table.
    pub fn touch(&mut self) {
        self.last_action = Some(std::time::Instant::now());
    }
    /// Deal the next board, which has its own dealer and vulnerability.
    pub fn redeal(&mut self) {
        let board = self.board + 1;
        let names = self.names.clone();
        let ai = std::mem::take(&mut self.ai);
        let connections = std::mem::take(&mut self.connections);
        let count_for_me = self.count_for_me;
        let system = self.system;
        let chosen_personas = self.chosen_personas;
        // The questions keep counting, so that an answer about the old deal
        // is not taken for one about the new.
        let robot_asked = self.robot_asked;
        *self = Self {
            names,
            board,
            dealer: dealer_of_board(board),
            connections,
            ai,
            count_for_me,
            system,
            robot_asked,
            chosen_personas,
            ..GameState::new()
        }
    }

    /// The last call that `seat` has made in the auction, if any.
    pub fn most_recent_bid(&self, seat: Seat) -> Option<Bid> {
        let first = seat - self.dealer;
        self.bids.iter().skip(first).step_by(4).next_back().copied()
    }

    pub fn bidder(&self) -> Option<Seat> {
        let n = self.bids.len();
        if n > 3 && self.bids[n - 3..] == [Bid::Pass, Bid::Pass, Bid::Pass] {
            None
        } else {
            Some(self.dealer + n)
        }
    }

    fn highest_contract_bid(&self) -> Option<Bid> {
        self.bids.iter().rev().find(|x| x.is_contract()).copied()
    }

    pub fn find_declarer(&self) -> Option<Seat> {
        let contract = self.highest_contract_bid()?;
        let mut winning_seat = self.dealer;
        for &x in self.bids.iter() {
            if x == contract {
                break;
            }
            winning_seat = winning_seat.next();
        }
        let mut declarer = self.dealer;
        let mut bids = self.bids.iter();
        if winning_seat != self.dealer && winning_seat != self.dealer.next().next() {
            bids.next();
            declarer = declarer.next();
        }
        for &x in bids.step_by(2) {
            if x.same_suit(contract) {
                return Some(declarer);
            }
            declarer = declarer.next().next();
        }
        None
    }

    pub fn dummy(&self) -> Option<Seat> {
        if self.bids.len() < 4
            || self.bids[self.bids.len() - 3..] != [Bid::Pass, Bid::Pass, Bid::Pass]
        {
            return None;
        }
        self.find_declarer().map(|s| s.next().next())
    }

    pub fn turn(&self) -> Option<Seat> {
        if let Some(seat) = self.bidder() {
            Some(seat)
        } else if let (Some(lead), Some(dummy)) = (self.lead, self.dummy()) {
            let declarer = dummy.next().next();
            let play_seat = match self.played.len() {
                0 | 4 => lead,
                n => lead + n,
            };
            // Once every trick is played, nobody is to play.  This reads no
            // hand, so that a game without the hands its player cannot see
            // (`GameState::seen_by`) says the same.
            if self.ns_tricks + self.ew_tricks == 13 {
                None
            } else if play_seat == dummy {
                Some(declarer)
            } else {
                Some(play_seat)
            }
        } else {
            None
        }
    }

    pub fn hand_playing(&self) -> Option<Seat> {
        if let Some(seat) = self.bidder() {
            Some(seat)
        } else {
            self.lead.map(|s| s + self.played.len())
        }
    }

    pub fn hand_visible_to(&self, hand: Seat, who: Seat) -> bool {
        let dummy = self.dummy();
        hand == who
            // Once declarer claims, the defenders see every hand.
            || (self.claimed && dummy.is_some_and(|dummy| (who - dummy) % 2 == 1))
            || (Some(hand) == dummy && Some(who.next().next()) == dummy)
            || (Some(hand.next().next()) == dummy && Some(who) == dummy)
            // The dummy is shown once the opening lead is made.
            || (Some(hand) == dummy && (!self.played.is_empty() || self.ns_tricks + self.ew_tricks > 0))
    }

    /// The game as `viewer` may see it, to draw their page from: without
    /// the cards of the hands they cannot see, of which it keeps only those
    /// already played, nor anything that only the server needs.
    pub fn seen_by(&self, viewer: Seat) -> GameState<()> {
        let mut seen = self.without_connections();
        seen.names = self.names.clone();
        seen.count_for_me = self.count_for_me;
        for seat in Seat::ALL {
            if !self.hand_done && !self.hand_visible_to(seat, viewer) {
                seen.hands[seat] = Cards::EMPTY;
                seen.original_hands[seat] = self.original_hands[seat] - self.hands[seat];
            }
        }
        seen
    }

    pub fn bid_is_legal(&self, seat: Seat, bid: Bid) -> bool {
        Some(seat) == self.bidder() && bid_follows(&self.bids, bid)
    }

    pub fn playable_cards(&self, seat: Seat, player: Seat) -> PlayableHand {
        let hand = self.hands[seat];
        let played_already = if self.count_for_me[player] {
            self.original_hands[seat] - hand
        } else {
            Cards::EMPTY
        };
        if !self.hand_visible_to(seat, player) {
            return PlayableHand {
                seat,
                hand: Cards::EMPTY,
                playable: Cards::EMPTY,
                played_already,
                longest: 0,
            };
        }
        let longest = longest_suit(self.original_hands[seat]);
        let playable = if let (Some(lead), Some(dummy)) = (self.lead, self.dummy()) {
            let declarer = dummy.next().next();
            if (player != seat && seat != dummy) || (seat == dummy && player != declarer) {
                return PlayableHand {
                    seat,
                    hand,
                    playable: Cards::EMPTY,
                    played_already,
                    longest,
                };
            }
            match self.played.len() {
                0 | 4 => {
                    if seat == lead {
                        hand
                    } else {
                        Cards::EMPTY
                    }
                }
                n => {
                    if seat == lead + n {
                        let suit = self.played[0].suit();
                        let mysuit = hand.in_suit(suit);
                        if mysuit.is_empty() {
                            hand
                        } else {
                            mysuit
                        }
                    } else {
                        Cards::EMPTY
                    }
                }
            }
        } else {
            Cards::EMPTY
        };
        PlayableHand {
            seat,
            hand,
            playable,
            played_already,
            longest,
        }
    }

    pub fn could_be_played(&self) -> Cards {
        if let Some(lead) = self.lead {
            match self.played.len() {
                0 | 4 => self.hands[lead],
                n => {
                    let seat = lead + n;
                    let suit = self.played[0].suit();
                    let mysuit = self.hands[seat].in_suit(suit);
                    if mysuit.is_empty() {
                        self.hands[seat]
                    } else {
                        mysuit
                    }
                }
            }
        } else {
            Cards::EMPTY
        }
    }

    /// The cards played to the trick that is not yet over, if any: none
    /// once four have been played and the next card has yet to start another.
    pub fn current_trick(&self) -> &[Card] {
        if self.played.len() == 4 {
            &[]
        } else {
            &self.played
        }
    }

    /// Starts the play once the auction is over: the player after the
    /// declarer leads, or the hand is done if it was passed out.
    pub fn start_play(&mut self) {
        self.lead = self.find_declarer().map(Seat::next);
        self.hand_done = self.lead.is_none();
    }

    /// Takes back every card, to where [`GameState::start_play`] left the
    /// deal.
    pub fn rewind_play(&mut self) {
        self.hands = self.original_hands;
        self.played.clear();
        self.tricks.clear();
        (self.ns_tricks, self.ew_tricks) = (0, 0);
        self.shown_out = no_cards();
        self.start_play();
    }

    /// The card that `seat` played to each finished trick, in order, with
    /// whether it led that trick and whether it won it.
    pub fn past_plays(&self, seat: Seat) -> impl Iterator<Item = (Card, bool, bool)> + '_ {
        self.tricks.iter().map(move |&(lead, cards)| {
            let winner = lead + bridge_solver::winner_so_far(&cards, self.trump());
            (cards[seat - lead], seat == lead, seat == winner)
        })
    }

    /// The played card still in front of `seat`, including the previous
    /// trick until the next one is led.
    pub fn card_in_front_of(&self, seat: Seat) -> Option<Card> {
        self.played.get(seat - self.lead?).copied()
    }

    /// The tricks that the declarer's side has taken, or `None` without a
    /// contract.
    pub fn declarer_tricks(&self) -> Option<usize> {
        Some(if self.find_declarer()?.is_north_south() {
            self.ns_tricks
        } else {
            self.ew_tricks
        })
    }

    /// The contract that the auction ended in and the tricks its declarer's
    /// side has taken, or `None` before the auction ends or when it was
    /// passed out.
    pub fn contract(&self) -> Option<Contract> {
        let declarer = self.find_declarer()?;
        let last = self.bids.iter().rposition(|b| b.is_contract())?;
        let after = &self.bids[last..];
        let doubling = [Bid::Redouble, Bid::Double].into_iter().find(|call| after.contains(call));
        Some(Contract {
            bid: self.bids[last],
            doubling,
            declarer,
            tricks: self.declarer_tricks()?,
            vulnerable: self.vulnerability().is_vulnerable(declarer),
        })
    }

    /// Play `card` from the hand whose turn it is.  The caller checks that
    /// the play is legal.
    pub fn play(&mut self, card: Card) {
        let Some(seat) = self.hand_playing() else {
            return;
        };
        if self.played.len() == 4 {
            self.played.clear();
        }
        if let Some(led) = self.played.first().map(|c| c.suit()) {
            if card.suit() != led {
                self.shown_out[seat] += Cards::ALL.in_suit(led);
            }
        }
        self.played.push(card);
        self.hands[seat] -= Cards::singleton(card);
        self.trick_finish();
        if self.ns_tricks + self.ew_tricks == 13 {
            self.hand_done = true;
        }
    }

    pub fn trick_finish(&mut self) {
        if self.played.len() == 4 {
            let cards = [self.played[0], self.played[1], self.played[2], self.played[3]];
            self.tricks.push((self.lead.unwrap(), cards));
            let winning_seat =
                self.lead.unwrap() + bridge_solver::winner_so_far(&self.played, self.trump());
            // Shift is how far the lead has shifted from last time.
            let shift = winning_seat as i32 - self.lead.unwrap() as i32;
            let shift = (shift + 4) % 4;
            self.lead = Some(winning_seat);
            if winning_seat.is_north_south() {
                self.ns_tricks += 1;
            } else {
                self.ew_tricks += 1;
            }
            // Adjust the "played" cards so they will appear in front of the
            // proper player.
            for _ in 0..shift {
                let x = self.played.remove(0);
                self.played.push(x);
            }
        }
    }

    /// What a column or row for `seat` is headed with on the page of
    /// `viewer`, which is turned to them: "You", the short name of whoever
    /// sits there, or where the seat is.
    pub fn label(&self, seat: Seat, viewer: Seat) -> &str {
        if seat == viewer {
            "You"
        } else {
            self.names[seat].short_name().unwrap_or(seat.place_from(viewer))
        }
    }
}

/// The auction of a game as a table, with what each call means.
pub struct AuctionTable<'a, C>(pub &'a GameState<C>);

#[with_template("[%" "%]" "auction.html")]
impl<'a, C> DisplayAs<HTML> for AuctionTable<'a, C> {}

/// A game's auction as seen from a seat: a column for each seat, starting
/// from the seat's left and ending with the seat itself, so that each
/// player's calls stay in the same column whoever deals.
pub struct AuctionFrom<'a, C>(pub &'a GameState<C>, pub Seat);

#[with_template("[%" "%]" "auction-from.html")]
impl<'a, C> DisplayAs<HTML> for AuctionFrom<'a, C> {}

/// The cards of a game's current trick, each in front of its player, to go
/// in an element of class `table`, as seen by the seat that is drawn at the
/// bottom, the second field.
pub struct TrickCards<'a, C>(pub &'a GameState<C>, pub Seat);

#[with_template("[%" "%]" "trick-cards.html")]
impl<'a, C> DisplayAs<HTML> for TrickCards<'a, C> {}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct PlayableHand {
    seat: Seat,
    pub hand: Cards,
    pub playable: Cards,
    played_already: Cards,
    /// The length of the longest suit the hand was dealt, which sizes its
    /// cards so that they stay the same size as it is played; 0 for a hand
    /// that is hidden, whose page must not tell its shape.
    longest: usize,
}

/// The length of the longest suit of `cards`.
pub(crate) fn longest_suit(cards: Cards) -> usize {
    bridge_deck::Suit::ALL.into_iter().map(|suit| cards.in_suit(suit).len()).max().unwrap_or(0)
}

#[with_template("[%" "%]" "hand.html")]
impl DisplayAs<HTML> for PlayableHand {}

impl PlayableHand {
    /// The hand without the cards already played, for a page that shows
    /// those elsewhere; its counts are still of the cards it was dealt.
    pub fn without_played(self) -> PlayableHand {
        PlayableHand { played_already: Cards::EMPTY, ..self }
    }

    /// The cards the hand was dealt, as far as the viewer counts them.
    pub fn cards(&self) -> Cards {
        self.hand + self.played_already
    }
    pub fn hcp(&self) -> usize {
        self.cards().high_card_points()
    }
    pub fn lhcp(&self) -> usize {
        self.cards().high_card_points() + self.cards().long_card_points()
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum Seat {
    South = 0,
    West = 1,
    North = 2,
    East = 3,
}
impl From<usize> for Seat {
    fn from(s: usize) -> Self {
        match s % 4 {
            x if x == Seat::South as usize => Seat::South,
            x if x == Seat::West as usize => Seat::West,
            x if x == Seat::North as usize => Seat::North,
            x if x == Seat::East as usize => Seat::East,
            _ => unreachable!(),
        }
    }
}
impl std::ops::Add<usize> for Seat {
    type Output = Seat;

    fn add(self, rhs: usize) -> Self::Output {
        (self as usize + rhs).into()
    }
}
/// How many seats clockwise `rhs` is from `self`, so that
/// `rhs + (self - rhs) == self`.
impl std::ops::Sub for Seat {
    type Output = usize;

    fn sub(self, rhs: Seat) -> usize {
        (self as usize + 4 - rhs as usize) % 4
    }
}
impl Seat {
    /// Where this seat sits on the page of `viewer`, which is turned to
    /// them: "You", "Left", "Partner" or "Right".
    pub fn place_from(self, viewer: Seat) -> &'static str {
        ["You", "Left", "Partner", "Right"][(self as usize + 4 - viewer as usize) % 4]
    }

    /// Every seat, in the order of their numbers.
    pub const ALL: [Seat; 4] = [Seat::South, Seat::West, Seat::North, Seat::East];

    pub fn next(self) -> Self {
        self + 1
    }
    pub fn name(self) -> &'static str {
        const NAMES: Seated<&'static str> = Seated::new(["S", "W", "N", "E"]);
        NAMES[self]
    }
    /// Whether this seat is North or South.
    pub fn is_north_south(self) -> bool {
        matches!(self, Seat::North | Seat::South)
    }
    pub fn long_name(self) -> &'static str {
        const NAMES: Seated<&'static str> = Seated::new(["south", "west", "north", "east"]);
        NAMES[self]
    }
}

/// The contract that an auction ends in ([`GameState::contract`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Contract {
    /// The last bid of the auction.
    pub bid: Bid,
    /// `Bid::Double` or `Bid::Redouble` if it was left doubled or redoubled.
    pub doubling: Option<Bid>,
    /// The seat that plays it.
    pub declarer: Seat,
    /// The tricks that the declarer's side took.
    pub tricks: usize,
    /// Whether the declarer's side was vulnerable.
    pub vulnerable: bool,
}

impl Contract {
    /// The score of the side of `seat`, with the declarer's side vulnerable
    /// or not as the board has it.
    /// The tricks the declarer's side took beyond those the contract
    /// needed, or how many it fell short as a negative number.
    pub fn over_tricks(self) -> isize {
        self.tricks as isize - (6 + self.bid.level().unwrap_or(0)) as isize
    }

    pub fn score_for(self, seat: Seat) -> i32 {
        let (level, strain) = match self.bid {
            Bid::Suit(level, suit) => (level, Some(suit)),
            Bid::NT(level) => (level, None),
            _ => return 0,
        };
        let times = match self.doubling {
            Some(Bid::Redouble) => 4,
            Some(_) => 2,
            None => 1,
        };
        let declarers = knowledge::score_times(self.vulnerable, level, strain, times, self.tricks);
        if seat.is_north_south() == self.declarer.is_north_south() {
            declarers
        } else {
            -declarers
        }
    }
}

impl std::str::FromStr for Seat {
    type Err = String;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        match s {
            "north" => Ok(Seat::North),
            "south" => Ok(Seat::South),
            "west" => Ok(Seat::West),
            "east" => Ok(Seat::East),
            _ => Err(format!("invalid seat: {}", s)),
        }
    }
}

#[derive(Debug, Default, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub struct Seated<T> {
    internal: [T; 4],
}

impl<T> From<[T; 4]> for Seated<T> {
    fn from(internal: [T; 4]) -> Self {
        Seated { internal }
    }
}
impl<T> Seated<T> {
    pub const fn new(internal: [T; 4]) -> Self {
        Seated { internal }
    }
    pub fn iter(&self) -> std::slice::Iter<'_, T> {
        self.internal.iter()
    }
}

impl<T> std::ops::Index<Seat> for Seated<T> {
    type Output = T;

    fn index(&self, index: Seat) -> &T {
        &self.internal[index as usize]
    }
}

impl<T> std::ops::IndexMut<Seat> for Seated<T> {
    fn index_mut(&mut self, index: Seat) -> &mut T {
        &mut self.internal[index as usize]
    }
}

#[test]
fn test_bidding_system_survives_redeal_and_serialization() {
    use display_as::format_as;
    let mut game = GameState::<()>::new();
    assert_eq!(BiddingSystem::Sayc, game.system);
    game.set_system(BiddingSystem::Sheets);
    game.redeal();
    assert_eq!(BiddingSystem::Sheets, game.system);
    // The convention that explains bids is the one chosen.
    assert_eq!(
        "Sheets",
        format_as!(HTML, game.table().name()).into_string()
    );

    let mut json: serde_json::Value = serde_json::to_value(&game).unwrap();
    assert_eq!(serde_json::json!("Sheets"), json["system"]);
    // A table serialized before systems existed gets the default system.
    json.as_object_mut().unwrap().remove("system");
    let old: GameState<()> = serde_json::from_value(json).unwrap();
    assert_eq!(BiddingSystem::default(), old.system);
}

#[test]
fn a_new_table_starts_at_a_random_board() {
    let boards: std::collections::HashSet<u32> = (0..200).map(|_| GameState::<()>::new().board).collect();
    assert!(boards.iter().all(|board| (1..=16).contains(board)));
    assert!(boards.len() > 8, "{boards:?}");
}

#[test]
fn a_board_fixes_the_dealer_and_the_vulnerability() {
    for board in 1..=40 {
        let game = GameState::<()>::on_board(board);
        assert_eq!(board, game.board);
        assert_eq!(dealer_of_board(board), game.dealer);
        assert_eq!(Vulnerability::of_board(board), game.vulnerability());
    }
    let first = GameState::<()>::on_board(1);
    assert_eq!(Seat::North, first.dealer);
    assert_eq!(Vulnerability::NONE, first.vulnerability());
    let fifth = GameState::<()>::on_board(5);
    assert_eq!(Seat::North, fifth.dealer);
    assert_eq!(Vulnerability::NORTH_SOUTH, fifth.vulnerability());
}

#[test]
fn a_redeal_moves_to_the_next_board() {
    let mut game = GameState::<()>::on_board(14);
    game.names[Seat::East] = PlayerName::Human("Eve".into());
    game.set_system(BiddingSystem::Sheets);
    // Through the end of a cycle of 16 boards.
    for board in 15..=18 {
        game.redeal();
        assert_eq!(board, game.board);
        assert_eq!(dealer_of_board(board), game.dealer);
        assert_eq!(Vulnerability::of_board(board), game.vulnerability());
        assert!(game.bids.is_empty());
    }
    assert_eq!(PlayerName::Human("Eve".into()), game.names[Seat::East]);
    assert_eq!(BiddingSystem::Sheets, game.system);
}

#[test]
fn a_game_saved_before_boards_is_on_board_one() {
    let mut json = serde_json::to_value(GameState::<()>::on_board(7)).unwrap();
    assert_eq!(serde_json::json!(7), json["board"]);
    json.as_object_mut().unwrap().remove("board");
    let old: GameState<()> = serde_json::from_value(json).unwrap();
    assert_eq!(1, old.board);
    assert_eq!(Vulnerability::NONE, old.vulnerability());
}

/// Once declarer claims, every hand is shown, and the robot plays as best it
/// can with all of them known.  West leads to the last two tricks of 1NT,
/// and only the ♠A takes one, since a heart lets North in to win the last.
#[test]
fn after_a_claim_the_robot_plays_double_dummy() {
    let mut game = GameState::<()>::on_board(3);
    game.bids = vec![Bid::NT(1), Bid::Pass, Bid::Pass, Bid::Pass];
    game.hands = ["D A4", "S A H 2", "H A D 2", "H K D 3"].map(|hand| hand.parse().unwrap()).into();
    game.lead = Some(Seat::West);
    game.claimed = true;
    let action = ai::choose_play(&serde_json::to_string(&game).unwrap()).unwrap();
    assert_eq!(Action::Play(Seat::West, Card::SA), serde_json::from_str(&action).unwrap());
}

/// A card sent by a browser must be one of the 52.  An offset of 64 or more
/// would shift past the end of a `Cards` bitset, so that `contains` tests
/// another card, or panics in a debug build.
#[test]
fn test_a_card_from_the_wire_must_be_a_real_card() {
    let play =
        |card: &str| serde_json::from_str::<Action>(&format!(r#"{{"Play":["South",{card}]}}"#));
    assert_eq!(
        Action::Play(Seat::South, Card::C2),
        play(r#"{"offset":2}"#).unwrap()
    );
    for suit in bridge_deck::Suit::ALL {
        for rank in 2..=14 {
            let card = Card::new(suit, rank);
            let json = serde_json::to_string(&card).unwrap();
            assert_eq!(card, serde_json::from_str::<Card>(&json).unwrap());
        }
    }
    for offset in [0, 1, 15, 16, 63, 64, 66, 255] {
        assert!(
            play(&format!(r#"{{"offset":{offset}}}"#)).is_err(),
            "offset {offset} is not a card"
        );
    }
}

/// South declares 1NT with four tricks left and leads a spade.  West shows
/// out, and dummy wins the trick.
#[cfg(test)]
fn west_shows_out() -> GameState<()> {
    let mut game = GameState::<()>::on_board(3);
    game.bids = vec![Bid::NT(1), Bid::Pass, Bid::Pass, Bid::Pass];
    game.lead = Some(Seat::South);
    game.hands = ["S AJ82", "D 5432", "S K963", "S Q754"]
        .map(|hand| hand.parse().unwrap())
        .into();
    for card in [Card::S8, Card::D5, Card::S9, Card::S7] {
        game.play(card);
    }
    game
}

#[test]
fn test_playing_records_who_shows_out() {
    let west_has_no_spades = Seated::new([Cards::EMPTY, Cards::SPADES, Cards::EMPTY, Cards::EMPTY]);
    let mut game = west_shows_out();
    assert_eq!(west_has_no_spades, game.shown_out);
    assert_eq!(Some(Seat::North), game.lead);
    assert_eq!(1, game.ns_tricks);

    // The robot is sent the record, and a table serialized without one has
    // nothing in it.
    let mut json = serde_json::to_value(&game).unwrap();
    let sent: GameState<()> = serde_json::from_value(json.clone()).unwrap();
    assert_eq!(west_has_no_spades, sent.shown_out);
    json.as_object_mut().unwrap().remove("shown_out");
    let old: GameState<()> = serde_json::from_value(json).unwrap();
    assert_eq!(no_cards(), old.shown_out);

    game.redeal();
    assert_eq!(no_cards(), game.shown_out);
}

#[test]
fn test_starting_gives_a_suit_to_the_other_hidden_hand() {
    let hand = |cards: &str| cards.parse::<Cards>().unwrap();
    let mut game = west_shows_out();
    // Declarer leads from dummy, and knows that East has every missing spade.
    let east_has_the_spades = bridge_solver::Starting {
        hands: [hand("S K63"), hand("S Q54"), hand("S AJ2"), Cards::EMPTY],
        unknown: hand("D 432"),
    };
    assert_eq!(Some(Seat::South), game.turn());
    assert_eq!(Some(east_has_the_spades), game.starting());

    // East, a defender, knows that declarer has the spades East cannot see.
    game.play(Card::S3);
    assert_eq!(Some(Seat::East), game.turn());
    assert_eq!(Some(east_has_the_spades), game.starting());

    // West has seen nobody else show out, so learns nothing.
    game.play(Card::S4);
    game.play(Card::SJ);
    assert_eq!(Some(Seat::West), game.turn());
    assert_eq!(
        Some(bridge_solver::Starting {
            hands: [hand("S K63"), hand("S 4"), hand("S J"), hand("D 432")],
            unknown: hand("S AQ52"),
        }),
        game.starting()
    );
}

#[test]
fn test_robot_finesses_a_hand_known_to_hold_the_queen() {
    use ai::PlayAI;
    let mut game = west_shows_out();
    game.play(Card::S3);
    game.play(Card::S4);
    // East has the queen, so the jack wins, and then the ace and king.
    assert_eq!(Card::SJ, ai::RandomPlay.play(&game));
}

/// The tricks declarer takes when the robot bids and plays `hands` in every
/// seat, or `None` when the deal is passed out.  Declarer uses what has been
/// shown out only if `declarer_remembers`, and likewise the defenders.
#[cfg(test)]
fn declarer_tricks(
    game: &mut GameState<()>,
    ai: &mut BridgeAi,
    hands: Seated<Cards>,
    declarer_remembers: bool,
    defenders_remember: bool,
) -> Option<usize> {
    game.redeal();
    // On board 1, where nobody is vulnerable, whatever board came before.
    game.board = 1;
    game.dealer = Seat::South;
    game.hands = hands;
    game.original_hands = hands;
    while game.bidder().is_some() {
        let Action::Bid(_, bid) = ai.play(game) else {
            unreachable!()
        };
        game.bids.push(bid);
    }
    let declarer = game.find_declarer()?;
    game.lead = Some(declarer.next());
    while let Some(turn) = game.turn() {
        let remembers = if turn == declarer {
            declarer_remembers
        } else {
            defenders_remember
        };
        let shown_out = game.shown_out;
        let tricks = std::mem::take(&mut game.tricks);
        if !remembers {
            game.shown_out = no_cards();
        } else {
            game.tricks = tricks.clone();
        }
        let Action::Play(_, card) = ai.play(game) else {
            unreachable!()
        };
        game.shown_out = shown_out;
        game.tricks = tricks;
        game.play(card);
    }
    Some(match declarer {
        Seat::North | Seat::South => game.ns_tricks,
        Seat::East | Seat::West => game.ew_tricks,
    })
}

/// Measure what remembering shown-out suits is worth, over the seeded deals
/// `VOID_FIRST..VOID_FIRST + VOID_DEALS`.  Each deal is played four times, and
/// the tricks declarer took are written to the file named by `VOID_REPORT`:
/// twice with nobody remembering, to show the noise, once with only declarer
/// remembering, and once with only the defenders.
#[test]
#[ignore]
fn measure_remembering_voids() {
    use rand::SeedableRng;
    let var =
        |name: &str, default: u64| std::env::var(name).map_or(default, |n| n.parse().unwrap());
    let first = var("VOID_FIRST", 0);
    let mut ai = BridgeAi::new();
    let mut game = GameState::<()>::new();
    let mut out = String::new();
    for seed in first..first + var("VOID_DEALS", 100) {
        let mut rng = rand::rngs::StdRng::seed_from_u64(seed);
        let mut deck = Cards::ALL;
        let mut deal = || deck.pick_rng(&mut rng, 13).unwrap();
        let hands: Seated<Cards> = [deal(), deal(), deal(), deal()].into();
        let mut tricks =
            |declarer, defenders| declarer_tricks(&mut game, &mut ai, hands, declarer, defenders);
        if let Some(nobody) = tricks(false, false) {
            out.push_str(&format!(
                "{seed} {nobody} {} {} {}\n",
                tricks(false, false).unwrap(),
                tricks(true, false).unwrap(),
                tricks(false, true).unwrap(),
            ));
        }
    }
    std::fs::write(std::env::var("VOID_REPORT").unwrap(), out).unwrap();
}
