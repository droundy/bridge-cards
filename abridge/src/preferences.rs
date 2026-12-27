//! What a player has chosen for how the table looks and sounds to them.  It
//! is kept in their browser, all in one cookie, since there are no accounts:
//! the server reads it from the request for the page and from the opening of
//! the page's websocket, and draws the page with it.  The settings change it
//! one `Preference` at a time, sent over the websocket, and the server sends
//! back the whole cookie for the page to keep.  Only the player's picture is
//! kept apart, by the page, being too big for a cookie (see `video.js`).

use crate::axum_server::{AvatarTheme, AVATAR_THEMES};
use axum_extra::extract::CookieJar;
use display_as::{with_template, DisplayAs, HTML};
use serde::{Deserialize, Serialize};

/// The name of the cookie.
pub(crate) const COOKIE: &str = "preferences";

/// Everything a player has chosen, as their cookie keeps it.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
#[serde(default)]
pub(crate) struct Preferences {
    /// The name they sit under, once they have chosen one.
    pub(crate) name: Option<String>,
    /// How the robots look to them: the slug of one of `AVATAR_THEMES`.
    pub(crate) robots: String,
    /// Whether a bell rings when it becomes their turn.
    pub(crate) bell: bool,
    /// Whether they are notified when it becomes their turn and they are not
    /// looking, if their browser lets the page.
    pub(crate) notices: bool,
    /// Whether the suits are red and black, as on cards, rather than in four
    /// colours.
    pub(crate) red_black: bool,
    /// Light or dark colours, or whichever their device is set to.
    pub(crate) scheme: Scheme,
    /// Whether to show points and play history at the player's tables.
    pub(crate) count_for_me: bool,
}

/// Light or dark colours, or whichever the device is set to.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
pub(crate) enum Scheme {
    #[default]
    System,
    Light,
    Dark,
}

impl Scheme {
    /// Each choice, with what the settings call it.
    pub(crate) const CHOICES: [(Scheme, &'static str); 3] =
        [(Scheme::System, "Device"), (Scheme::Light, "Light"), (Scheme::Dark, "Dark")];

    /// What the page's CSS calls it, in `data-scheme`.
    pub(crate) fn slug(self) -> &'static str {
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
            robots: AVATAR_THEMES[0].slug.to_string(),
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
pub(crate) enum Preference {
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
    pub(crate) fn parse(text: &str) -> Option<Self> {
        serde_json::from_str::<Message>(text).ok().map(|m| m.preference)
    }

    pub(crate) fn cookie_key(&self) -> &'static str {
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
    /// What the cookies of a request say, or the defaults.  A name from the
    /// cookie that kept it before there were preferences is still taken.
    pub(crate) fn from_cookies(jar: &CookieJar) -> Self {
        let mut preferences = jar
            .get(COOKIE)
            .and_then(|c| serde_urlencoded::from_str::<Preferences>(c.value()).ok())
            .unwrap_or_default();
        preferences.name = preferences
            .name
            .as_deref()
            .or_else(|| jar.get("name").map(|c| c.value()))
            .and_then(crate::clean_name);
        if AvatarTheme::named(&preferences.robots).is_none() {
            preferences.robots = Preferences::default().robots;
        }
        preferences
    }

    /// The value of the cookie that keeps them, which needs no quoting: it
    /// is form-encoded, with no spaces, commas or semicolons.
    pub(crate) fn cookie(&self) -> String {
        serde_urlencoded::to_string(self).expect("preferences are a flat list of plain values")
    }

    /// Makes the change, if it is one that can be made.
    pub(crate) fn change(&mut self, change: Preference) {
        match change {
            Preference::Robots(theme) => {
                if AvatarTheme::named(&theme).is_some() {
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
    pub(crate) fn theme(&self) -> &'static AvatarTheme {
        AvatarTheme::named(&self.robots).unwrap_or(&AVATAR_THEMES[0])
    }

    /// The message that tells the page to keep them, as the JSON that it
    /// tells from the others by its key.
    pub(crate) fn keep_message(&self, key: &str) -> String {
        serde_json::json!({ "preferences": self.cookie(), "key": key }).to_string()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use axum_extra::extract::cookie::Cookie;

    fn jar(cookies: &[(&'static str, String)]) -> CookieJar {
        cookies.iter().fold(CookieJar::new(), |jar, (name, value)| jar.add(Cookie::new(*name, value.clone())))
    }

    #[test]
    fn preferences_come_back_from_their_cookie() {
        let mut preferences = Preferences { name: Some("Eat; me, 100% \\ \"ok\"".to_string()), ..Preferences::default() };
        preferences.change(Preference::Robots("cats".to_string()));
        preferences.change(Preference::Bell(false));
        preferences.change(Preference::RedBlack(true));
        preferences.change(Preference::Scheme(Scheme::Dark));
        preferences.change(Preference::CountForMe(true));
        let cookie = preferences.cookie();
        assert!(!cookie.contains([' ', ';', ',', '"', '\\']), "{cookie}");
        assert_eq!(preferences, Preferences::from_cookies(&jar(&[(COOKIE, cookie)])));
        // With no name chosen there is none in the cookie either.
        let cookie = Preferences::default().cookie();
        assert_eq!(Preferences::default(), Preferences::from_cookies(&jar(&[(COOKIE, cookie)])));
    }

    #[test]
    fn what_cannot_be_read_is_left_as_it_was() {
        assert_eq!(Preferences::default(), Preferences::from_cookies(&jar(&[])));
        assert_eq!(Preferences::default(), Preferences::from_cookies(&jar(&[(COOKIE, "%%%".to_string())])));
        let dogs = Preferences::from_cookies(&jar(&[(COOKIE, "robots=dogs&bell=false".to_string())]));
        assert_eq!(Preferences { bell: false, ..Preferences::default() }, dogs);
        let mut preferences = Preferences::default();
        preferences.change(Preference::Robots("dogs".to_string()));
        assert_eq!(Preferences::default(), preferences);
    }

    #[test]
    fn the_old_name_cookie_is_still_read() {
        let old = jar(&[("name", "Old Name".to_string())]);
        assert_eq!(Some("Old Name".to_string()), Preferences::from_cookies(&old).name);
        let both = jar(&[("name", "Old Name".to_string()), (COOKIE, "name=New+Name".to_string())]);
        assert_eq!(Some("New Name".to_string()), Preferences::from_cookies(&both).name);
    }

    #[test]
    fn a_preference_is_sent_as_the_page_reads_it() {
        let html = display_as::format_as!(HTML, Preference::Bell(false)).into_string();
        assert_eq!(r#" onclick="send_message('{&quot;Preference&quot;:{&quot;Bell&quot;:false}}')""#, html);
        assert_eq!(Some(Preference::Bell(false)), Preference::parse(r#"{"Preference":{"Bell":false}}"#));
        assert_eq!(None, Preference::parse(r#""Redeal""#));
    }
}
