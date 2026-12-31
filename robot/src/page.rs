//! The page of a table, as each player sees it.  The server sends each
//! player a [`TableView`] of the table, without the hands they cannot see,
//! and their page's worker draws it with [`table_page`], in the robot's wasm,
//! so that the server does none of the work of saying what the calls mean
//! and giving the hint, which can take seconds when an auction is new.  The
//! server draws the first page itself, from the same view.

use crate::{Action, Bid, GameState, PlayerName, Seat, Seated};
use bridge_deck::{Card, Suit};
use display_as::{format_as, with_template, DisplayAs, HTML};
use serde::{Deserialize, Serialize};
use wasm_bindgen::prelude::*;

mod preferences;
pub use preferences::{Preference, Preferences, Scheme, Theme, THEMES};

static BIDS: &[Bid] = &[
    Bid::Suit(1, Suit::Clubs),
    Bid::Suit(1, Suit::Diamonds),
    Bid::Suit(1, Suit::Hearts),
    Bid::Suit(1, Suit::Spades),
    Bid::NT(1),
    Bid::Suit(2, Suit::Clubs),
    Bid::Suit(2, Suit::Diamonds),
    Bid::Suit(2, Suit::Hearts),
    Bid::Suit(2, Suit::Spades),
    Bid::NT(2),
    Bid::Suit(3, Suit::Clubs),
    Bid::Suit(3, Suit::Diamonds),
    Bid::Suit(3, Suit::Hearts),
    Bid::Suit(3, Suit::Spades),
    Bid::NT(3),
    Bid::Suit(4, Suit::Clubs),
    Bid::Suit(4, Suit::Diamonds),
    Bid::Suit(4, Suit::Hearts),
    Bid::Suit(4, Suit::Spades),
    Bid::NT(4),
    Bid::Suit(5, Suit::Clubs),
    Bid::Suit(5, Suit::Diamonds),
    Bid::Suit(5, Suit::Hearts),
    Bid::Suit(5, Suit::Spades),
    Bid::NT(5),
    Bid::Suit(6, Suit::Clubs),
    Bid::Suit(6, Suit::Diamonds),
    Bid::Suit(6, Suit::Hearts),
    Bid::Suit(6, Suit::Spades),
    Bid::NT(6),
    Bid::Suit(7, Suit::Clubs),
    Bid::Suit(7, Suit::Diamonds),
    Bid::Suit(7, Suit::Hearts),
    Bid::Suit(7, Suit::Spades),
    Bid::NT(7),
    Bid::Pass,
    Bid::Double,
    Bid::Redouble,
];

enum IsMe<T> {
    Me(T),
    Other(T, Seat),
}

#[with_template("[%" "%]" "page/player-name.html")]
impl<'a> DisplayAs<HTML> for IsMe<PlayerName> {}

/// A name with each word in a span of its own, so that a tile can break it
/// between words, and with the length of its longest word, by which a tile
/// makes the name smaller to fit.
struct Words<'a>(&'a str);

impl Words<'_> {
    fn longest(&self) -> usize {
        self.0.split_whitespace().map(|word| word.chars().count()).max().unwrap_or(0)
    }
}

#[with_template("[%" "%]" "page/name-words.html")]
impl<'a> DisplayAs<HTML> for Words<'a> {}


/// What the player at a seat sees of their table, from which their page is
/// drawn: the server sends it, and the page's worker draws it in wasm
/// ([`table_page`]), so that the server does none of the work of saying
/// what the calls mean and giving the hint.
#[derive(Serialize, Deserialize)]
pub struct TableView {
    /// The player's seat.
    pub seat: Seat,
    /// The game as they may see it ([`GameState::seen_by`]).
    pub game: GameState<()>,
    pub preferences: Preferences,
    /// Whether the robots are playing at the table, in someone's browser.
    pub robots: bool,
    /// Whether the robot is acting for this player (`Action::ActForMe`).
    pub acting_for_me: bool,
    /// Who is in the video call.
    pub in_call: Seated<bool>,
}
#[with_template("[%" "%]" "page/player.html")]
impl DisplayAs<HTML> for TableView {}

/// The HTML of the page's table, from the JSON of a message `{"table":
/// view}` with a [`TableView`] in it, as the server sends it.  None for
/// JSON that isn't one.
#[wasm_bindgen]
pub fn table_page(message: &str) -> Option<String> {
    crate::utils::set_panic_hook();
    #[derive(Deserialize)]
    struct Message {
        table: TableView,
    }
    let message: Message = serde_json::from_str(message).ok()?;
    Some(format_as!(HTML, message.table).into_string())
}

impl TableView {
    /// The message that sends the view to the page, as [`table_page`] reads
    /// it.
    pub fn message(&self) -> String {
        serde_json::json!({ "table": self }).to_string()
    }

    fn act_for_me(&self) -> bool {
        self.acting_for_me
    }

    /// What the finished hand came to, from the player's side: the tricks
    /// made or the undertricks and the score, or that it was passed out.
    fn result(&self) -> display_as::FormattedString<HTML> {
        let text = match self.game.contract() {
            Some(contract) => {
                let over = contract.over_tricks();
                let tricks = if over >= 0 {
                    format!("Made {}", contract.tricks)
                } else {
                    format!("Down {}", -over)
                };
                format!("{tricks} · <b>{:+}</b>", contract.score_for(self.seat))
            }
            None => "Passed out".to_string(),
        };
        display_as::FormattedString::from_formatted(text)
    }

    /// Whether anyone but the player sits at the table, in which case the
    /// page doesn't start the robots that its browser remembers using.
    fn others_seated(&self) -> bool {
        Seat::ALL.into_iter().any(|seat| seat != self.seat && !self.game.names[seat].not_human())
    }

    /// Whether the player is declarer, playing, and may claim the rest.
    fn may_claim(&self) -> bool {
        let declarer = self.game.dummy().map(|dummy| dummy + 2);
        Some(self.seat) == declarer && self.game.lead.is_some() && !self.game.hand_done && !self.game.claimed
    }

    /// What the menu's button for `Action::ActForMe` says, or nothing once
    /// the hand is over.
    fn act_for_me_label(&self) -> &'static str {
        match (self.game.hand_done, self.game.bidder().is_some(), self.act_for_me()) {
            (true, _, _) => "",
            (_, true, false) => "Bid for me",
            (_, true, true) => "Stop bidding for me",
            (_, false, false) => "Play for me",
            (_, false, true) => "Stop playing for me",
        }
    }

    fn cards_played(&self) -> usize {
        4 * (self.game.ns_tricks + self.game.ew_tricks) + self.game.current_trick().len()
    }

    /// The zero-based trick still on the table, including a completed
    /// trick until the next lead. The final trick goes straight to the strip.
    fn center_trick(&self) -> Option<usize> {
        if self.game.hand_done || self.game.played.is_empty() {
            return None;
        }
        self.cards_played().checked_sub(1).map(|played| played / 4)
    }

    fn auction_system(&self) -> impl DisplayAs<HTML> {
        let current = self.game.system;
        format_as!(HTML,
            "<div class=\"auction-system systems\">"
            if self.game.bids.is_empty() {
                "<details><summary>Bidding system</summary><div class=\"system-options\">"
                for system in crate::BiddingSystem::ALL {
                    "<button" if system == current { " disabled" }
                    else { Action::SetSystem(system) }
                    ">" system.name() "</button>"
                }
                "</div></details>"
            }
            "<a href=\"/booklet/" current.slug() "\" target=\"booklet\">" current.name() " booklet</a>"
            "</div>"
        )
    }

    /// The number, from 0, of the latest trick to leave the table: a
    /// finished trick stays in the middle until the next one is led.
    fn last_trick_number(&self) -> Option<usize> {
        let finished = self.game.tricks.len();
        let on_table = self.center_trick().is_some_and(|trick| trick < finished);
        (finished - usize::from(on_table)).checked_sub(1)
    }

    /// The latest trick to leave the table, if any.  The copy beside the
    /// table (`flying`) is where its cards fly to as they leave it.
    fn last_trick(&self, flying: bool) -> Option<impl DisplayAs<HTML> + '_> {
        let trick = self.last_trick_number()?;
        let me = self.seat;
        Some(format_as!(HTML,
            "<small>Last trick</small>"
            for seat in [me + 2, me + 1, me + 3, me] {
                if let Some((card, _, won)) = self.game.past_plays(seat).nth(trick) {
                    "<span" if won { " class=\"won\"" }
                    if flying { " style=\"--play-transition: " self.play_transition_name(seat, card, trick) "\"" }
                    ">" card "</span>"
                }
            }
        ))
    }

    /// A played card, on the table or in the strip of tricks, named for its
    /// flight, and marked when it may fly from a hand that the player can
    /// see, where it is only its rank.
    fn flight_card(&self, seat: Seat, card: Card, trick: usize) -> impl DisplayAs<HTML> + '_ {
        let from_hand = self.game.hand_visible_to(seat, self.seat);
        format_as!(HTML,
            "<span class=\"flight-card" if from_hand { " from-hand" } "\" style=\"--play-transition: "
            self.play_transition_name(seat, card, trick) "\">" card "</span>")
    }

    fn play_transition_name(&self, seat: Seat, card: Card, trick: usize) -> String {
        if self.game.hand_visible_to(seat, self.seat) {
            format!("played-{card:?}")
        } else {
            format!("played-{}-{trick}", seat.long_name())
        }
    }

    /// The hidden hand's next card starts behind its avatar. Once it is
    /// played, that position takes the name for the following trick.
    fn card_origin(&self, seat: Seat) -> Option<String> {
        let lead = self.game.lead?;
        if self.game.hand_done || self.game.hand_visible_to(seat, self.seat) {
            return None;
        }
        let already_played = seat - lead < self.game.current_trick().len();
        let next_trick = self.game.ns_tricks + self.game.ew_tricks + usize::from(already_played);
        // A hand that has played every card has none to start anywhere.
        if next_trick == 13 {
            return None;
        }
        Some(format!("played-{}-{next_trick}", seat.long_name()))
    }

    fn hand(&self, seat: Seat, place: &'static str) -> Hand<'_> {
        Hand { player: self, seat, place }
    }

    /// What is at the top of the hand of `seat`: the player's name, on a
    /// square tile for their picture, which every seat has, in or out of a
    /// call, so that the table looks the same either way.
    fn tile(&self, seat: Seat) -> SeatTile {
        let kind = if seat == self.seat {
            TileKind::Mine
        } else if self.in_call[self.seat] && self.in_call[seat] {
            TileKind::Peer
        } else if self.game.names[seat].is_robot() {
            TileKind::Robot
        } else {
            TileKind::Absent
        };
        SeatTile {
            name: self.get_name(seat),
            seat,
            kind,
            persona: self.game.names[seat].persona(),
            theme: self.preferences.theme().slug,
            card_origin: self.card_origin(seat),
            counts: None,
        }
    }

    /// The picture of the robot's persona at `seat`, if a robot sits there.
    fn persona_picture(&self, seat: Seat) -> Option<String> {
        let persona = self.game.names[seat].persona()?;
        Some(avatar_url(self.preferences.theme().slug, persona))
    }

    /// The persona whose picture stands for each theme in the settings, the
    /// same one in all of them so that they can be compared, and another
    /// for each board.  The page picks another each time the settings are
    /// opened, from [`TableView::persona_files`].
    fn theme_sample(&self) -> String {
        let personas: Vec<_> = crate::Persona::everyone().collect();
        personas[self.game.board as usize % personas.len()].file_name()
    }

    /// The file name of every persona's picture, with spaces between.
    fn persona_files(&self) -> String {
        crate::Persona::everyone().map(|p| p.file_name()).collect::<Vec<_>>().join(" ")
    }

    fn get_name(&self, seat: Seat) -> IsMe<PlayerName> {
        if self.seat == seat {
            IsMe::Me(self.game.names[seat].clone())
        } else {
            IsMe::Other(self.game.names[seat].clone(), seat)
        }
    }
}

/// What is at a seat, as a tile for a picture shows it.
#[derive(Clone, Copy)]
enum TileKind {
    /// The player's own.
    Mine,
    /// Someone in the call.
    Peer,
    /// A robot's.
    Robot,
    /// Someone who is not in the call, or nobody.
    Absent,
}

impl TileKind {
    /// What the page's styles and script know it by.
    fn class(self) -> &'static str {
        match self {
            TileKind::Mine => "mine",
            TileKind::Peer => "peer",
            TileKind::Robot => "robot",
            TileKind::Absent => "absent",
        }
    }

    /// The outline of the icon on a tile that has no picture.
    fn avatar(self) -> &'static str {
        match self {
            // Material Symbols "smart_toy".
            TileKind::Robot => "M160-360q-50 0-85-35t-35-85q0-50 35-85t85-35v-80q0-33 23.5-56.5T240-760h120q0-50 35-85t85-35q50 0 85 35t35 85h120q33 0 56.5 23.5T800-680v80q50 0 85 35t35 85q0 50-35 85t-85 35v160q0 33-23.5 56.5T720-120H240q-33 0-56.5-23.5T160-200v-160Zm200-80q25 0 42.5-17.5T420-500q0-25-17.5-42.5T360-560q-25 0-42.5 17.5T300-500q0 25 17.5 42.5T360-440Zm240 0q25 0 42.5-17.5T660-500q0-25-17.5-42.5T600-560q-25 0-42.5 17.5T540-500q0 25 17.5 42.5T600-440ZM360-280h240q17 0 28.5-11.5T640-320q0-17-11.5-28.5T600-360H360q-17 0-28.5 11.5T320-320q0 17 11.5 28.5T360-280Zm-120 80h480v-480H240v480Zm240-240Z",
            // Material Symbols "person".
            _ => "M480-480q-66 0-113-47t-47-113q0-66 47-113t113-47q66 0 113 47t47 113q0 66-47 113t-113 47ZM160-240v-32q0-34 17.5-62.5T224-378q62-31 126-46.5T480-440q66 0 130 15.5T736-378q29 15 46.5 43.5T800-272v32q0 33-23.5 56.5T720-160H240q-33 0-56.5-23.5T160-240Zm80 0h480v-32q0-11-5.5-20T700-306q-54-27-109-40.5T480-360q-56 0-111 13.5T260-306q-9 5-14.5 14t-5.5 20v32Zm240-320q33 0 56.5-23.5T560-640q0-33-23.5-56.5T480-720q-33 0-56.5 23.5T400-640q0 33 23.5 56.5T480-560Zm0-80Zm0 400Z",
        }
    }
}

/// The top of a hand: the name at a seat, on a tile for a picture, and then
/// the opening of the `cards` that the hand goes on to hold, which the hand
/// closes.  The page's script puts the
/// picture and the buttons in the tile, and keeps them across the redrawing
/// that replaces it.
struct SeatTile {
    name: IsMe<PlayerName>,
    seat: Seat,
    kind: TileKind,
    /// The persona that the robot is, whose picture is shown in place of the
    /// icon, and which the player clicks to choose another.
    persona: Option<&'static crate::Persona>,
    /// The theme of the personas' pictures, which the player chose.
    theme: &'static str,
    card_origin: Option<String>,
    /// The hand's points and whether its player is counting, if the player
    /// may see them.
    counts: Option<display_as::FormattedString<HTML>>,
}

impl SeatTile {
    fn with_counts(self, counts: Option<display_as::FormattedString<HTML>>) -> Self {
        SeatTile { counts, ..self }
    }

    /// Where the picture of `persona` is.
    fn avatar(&self, persona: &crate::Persona) -> String {
        avatar_url(self.theme, persona)
    }
}
#[with_template("[%" "%]" "page/seat-tile.html")]
impl DisplayAs<HTML> for SeatTile {}

/// Where the picture of `persona` is, in the pictures' `theme`.
fn avatar_url(theme: &str, persona: &crate::Persona) -> String {
    format!("/avatars/{theme}/{}.webp", persona.file_name())
}

/// The hand of `seat` at its `place` on the table ("top", "left", "right"
/// or "bottom"), as `player` sees it.
struct Hand<'a> {
    player: &'a TableView,
    seat: Seat,
    place: &'static str,
}
#[with_template("[%" "%]" "page/hand.html")]
impl DisplayAs<HTML> for Hand<'_> {}

impl Hand<'_> {
    /// What the hand's tile says of its points as dealt, and of whether its
    /// player is counting: every hand's points once the hand is done, and
    /// while it is played, those that Count for me shows me.
    fn counts(&self) -> Option<display_as::FormattedString<HTML>> {
        let game = &self.player.game;
        let seat = self.seat;
        let h = game.original_hands[seat];
        let hcp = h.high_card_points();
        let lhcp = hcp + h.long_card_points();
        let points = || format_as!(HTML,
            "<span>" hcp " HCP</span><span>" lhcp " LHCP</span><span>" game.shcp_text(seat, h) "</span>");
        if game.hand_done {
            return Some(points());
        }
        let count_for_me = self.player.preferences.count_for_me;
        let counting = if seat == self.player.seat { count_for_me } else { game.count_for_me[seat] };
        let shown = count_for_me && !game.playable_cards(seat, self.player.seat).hand.is_empty();
        (counting || shown).then(|| format_as!(HTML,
            if counting { "<span>Counting</span>" } if shown { points() }))
    }
}


/// A page draws the same from the game as its player may see it
/// ([`GameState::seen_by`]) as from the whole game, at every step of an
/// auction and its play, and after a claim, whoever is looking and counting.
#[test]
fn a_page_needs_no_hand_that_its_player_cannot_see() {
    let draw = |seat: Seat, game: GameState<()>, counting: bool| {
        let preferences = Preferences { count_for_me: counting, ..Preferences::default() };
        let view = TableView { seat, game, preferences, robots: false, acting_for_me: false, in_call: Seated::default() };
        format_as!(HTML, view).into_string()
    };
    let whole = |g: &GameState<()>| -> GameState<()> { serde_json::from_str(&serde_json::to_string(g).unwrap()).unwrap() };
    for board in 1..=4 {
        let mut g = GameState::<()>::on_board(board);
        g.count_for_me[g.dealer.next()] = true;
        for call in [Bid::Suit(1, Suit::Spades), Bid::Pass, Bid::Suit(2, Suit::Spades), Bid::Pass, Bid::Pass, Bid::Pass] {
            g.bids.push(call);
        }
        g.start_play();
        loop {
            for seat in Seat::ALL {
                for counting in [false, true] {
                    assert_eq!(draw(seat, whole(&g), counting), draw(seat, g.seen_by(seat), counting),
                        "{seat:?} on board {board} after {} cards", g.played.len() + 4 * g.tricks.len());
                }
            }
            let Some(seat) = g.hand_playing().filter(|_| !g.hand_done) else { break };
            let hand = g.hands[seat];
            let led = g.played.first().filter(|_| g.played.len() < 4).map(|card| card.suit());
            let following = led.map(|suit| hand.in_suit(suit)).filter(|cards| !cards.is_empty());
            g.play(following.unwrap_or(hand).next().unwrap());
            // Declarer claims halfway through the play on the last board.
            if board == 4 && g.tricks.len() == 6 && g.played.len() == 4 {
                g.claimed = true;
            }
        }
    }
}
