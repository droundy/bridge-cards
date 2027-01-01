//! What a player has chosen for how the table looks and sounds to them.  It
//! is kept in their browser, all in one cookie, since there are no accounts:
//! the server reads it (abridge's `preferences.rs`) and sends it with each
//! view of the table, which is drawn with it.  The settings change it one
//! `Preference` at a time, sent over the websocket, and the server sends
//! back the whole cookie for the page to keep.  Only the player's picture is
//! kept apart, by the page, being too big for a cookie (see `video.js`).

use display_as::{with_template, DisplayAs, HTML};
use serde::{Deserialize, Serialize};

/// A set of pictures of the personas, one of which each player chooses for
/// how the robots look to them.  The server has the pictures.
pub struct Theme {
    /// What its folder and its addresses call it.
    pub slug: &'static str,
    /// What the player chooses it by.
    pub name: &'static str,
}

/// The themes the players can choose from, the first being the one that they
/// see until they choose.
pub static THEMES: [Theme; 8] = [
    Theme { slug: "people", name: "People" },
    Theme { slug: "cats", name: "Cats" },
    Theme { slug: "chibi", name: "Chibi cats" },
    Theme { slug: "beasts", name: "Fabulous beasts" },
    Theme { slug: "fairies", name: "Fairies" },
    Theme { slug: "merfolk", name: "Merfolk" },
    Theme { slug: "elves", name: "Elves" },
    Theme { slug: "dragons", name: "Dragons" },
];

impl Theme {
    /// The theme that `slug` names, if there is one.
    pub fn named(slug: &str) -> Option<&'static Theme> {
        THEMES.iter().find(|t| t.slug == slug)
    }
}

/// Everything a player has chosen, as their cookie keeps it.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
#[serde(default)]
pub struct Preferences {
    /// The name they sit under, once they have chosen one.
    pub name: Option<String>,
    /// How the robots look to them: the slug of one of `THEMES`.
    pub robots: String,
    /// Whether a bell rings when it becomes their turn.
    pub bell: bool,
    /// Whether they are notified when it becomes their turn and they are not
    /// looking, if their browser lets the page.
    pub notices: bool,
    /// Whether the suits are red and black, as on cards, rather than in four
    /// colours.
    pub red_black: bool,
    /// Light or dark colours, or whichever their device is set to.
    pub scheme: Scheme,
    /// Whether to show points and play history at the player's tables.
    pub count_for_me: bool,
}

/// Light or dark colours, or whichever the device is set to.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
pub enum Scheme {
    #[default]
    System,
    Light,
    Dark,
}

impl Scheme {
    /// Each choice, with what the settings call it.
    pub const CHOICES: [(Scheme, &'static str); 3] =
        [(Scheme::System, "Device"), (Scheme::Light, "Light"), (Scheme::Dark, "Dark")];

    /// What the page's CSS calls it, in `data-scheme`.
    pub fn slug(self) -> &'static str {
        match self {
            Scheme::System => "system",
            Scheme::Light => "light",
            Scheme::Dark => "dark",
        }
    }
}

impl Default for Preferences {
    fn default() -> Self {
        Preferences {
            name: None,
            robots: THEMES[0].slug.to_string(),
            bell: true,
            notices: true,
            red_black: false,
            scheme: Scheme::System,
            count_for_me: false,
        }
    }
}

/// One change to a player's preferences, which a setting sends when it is
/// clicked, as an `Action` does.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub enum Preference {
    /// How the robots look, by the slug of a theme.
    Robots(String),
    Bell(bool),
    Notices(bool),
    RedBlack(bool),
    Scheme(Scheme),
    CountForMe(bool),
}

#[with_template(r#" onclick="send_message('"# serde_json::to_string(&Message { preference: self.clone() }).unwrap() r#"')""#)]
impl DisplayAs<HTML> for Preference {}

/// A `Preference` as it is sent over the websocket, which tells it from an
/// `Action`.
#[derive(Serialize, Deserialize)]
struct Message {
    #[serde(rename = "Preference")]
    preference: Preference,
}

impl Preference {
    /// The change that `text` from a websocket asks for, if it is one.
    pub fn parse(text: &str) -> Option<Self> {
        // Pages send it as it is written in their settings, so this skips
        // the parse of every other message, such as a long video signal.
        if !text.starts_with(r#"{"Preference":"#) {
            return None;
        }
        serde_json::from_str::<Message>(text).ok().map(|m| m.preference)
    }

    pub fn cookie_key(&self) -> &'static str {
        match self {
            Preference::Robots(_) => "robots",
            Preference::Bell(_) => "bell",
            Preference::Notices(_) => "notices",
            Preference::RedBlack(_) => "red_black",
            Preference::Scheme(_) => "scheme",
            Preference::CountForMe(_) => "count_for_me",
        }
    }
}

impl Preferences {
    /// Makes the change, if it is one that can be made.
    pub fn change(&mut self, change: Preference) {
        match change {
            Preference::Robots(theme) => {
                if Theme::named(&theme).is_some() {
                    self.robots = theme;
                }
            }
            Preference::Bell(bell) => self.bell = bell,
            Preference::Notices(notices) => self.notices = notices,
            Preference::RedBlack(red_black) => self.red_black = red_black,
            Preference::Scheme(scheme) => self.scheme = scheme,
            Preference::CountForMe(count_for_me) => self.count_for_me = count_for_me,
        }
    }

    /// The theme that the robots are shown in.
    pub fn theme(&self) -> &'static Theme {
        Theme::named(&self.robots).unwrap_or(&THEMES[0])
    }
}

#[test]
fn a_preference_is_sent_as_the_page_reads_it() {
    let html = display_as::format_as!(HTML, Preference::Bell(false)).into_string();
    assert_eq!(r#" onclick="send_message('{&quot;Preference&quot;:{&quot;Bell&quot;:false}}')""#, html);
    assert_eq!(Some(Preference::Bell(false)), Preference::parse(r#"{"Preference":{"Bell":false}}"#));
    assert_eq!(None, Preference::parse(r#""Redeal""#));
}

#[test]
fn an_unknown_theme_is_not_chosen() {
    let mut preferences = Preferences::default();
    preferences.change(Preference::Robots("dogs".to_string()));
    assert_eq!(Preferences::default(), preferences);
}
