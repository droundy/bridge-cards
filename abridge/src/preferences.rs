//! How a player's `Preferences` (`bridge-game/src/preferences.rs`) are kept in
//! their browser, all in one cookie, since there are no accounts: the server
//! reads it from the request for the page and from the opening of the page's
//! websocket, and sends back the whole cookie for the page to keep after
//! each change.

use axum_extra::extract::CookieJar;
pub(crate) use bridge_game::{Preference, Preferences};
use bridge_game::Theme;

/// The name of the cookie.
pub(crate) const COOKIE: &str = "preferences";

/// Reading and writing `Preferences` as their cookie.
pub(crate) trait Cookie: Sized {
    /// What the cookies of a request say, or the defaults.  A name from the
    /// cookie that kept it before there were preferences is still taken.
    fn from_cookies(jar: &CookieJar) -> Self;
    /// The value of the cookie that keeps them, which needs no quoting: it
    /// is form-encoded, with no spaces, commas or semicolons.
    fn cookie(&self) -> String;
    /// The message that tells the page to keep them, as the JSON that it
    /// tells from the others by its key.
    fn keep_message(&self, key: &str) -> String {
        serde_json::json!({ "preferences": self.cookie(), "key": key }).to_string()
    }
}

impl Cookie for Preferences {
    fn from_cookies(jar: &CookieJar) -> Self {
        let mut preferences = jar
            .get(COOKIE)
            .and_then(|c| serde_urlencoded::from_str::<Preferences>(c.value()).ok())
            .unwrap_or_default();
        preferences.name = preferences
            .name
            .as_deref()
            .or_else(|| jar.get("name").map(|c| c.value()))
            .and_then(crate::clean_name);
        if Theme::named(&preferences.robots).is_none() {
            preferences.robots = Preferences::default().robots;
        }
        preferences
    }

    fn cookie(&self) -> String {
        serde_urlencoded::to_string(self).expect("preferences are a flat list of plain values")
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use axum_extra::extract::cookie;
    use bridge_game::Scheme;

    fn jar(cookies: &[(&'static str, String)]) -> CookieJar {
        cookies.iter().fold(CookieJar::new(), |jar, (name, value)| jar.add(cookie::Cookie::new(*name, value.clone())))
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
    }

    #[test]
    fn the_old_name_cookie_is_still_read() {
        let old = jar(&[("name", "Old Name".to_string())]);
        assert_eq!(Some("Old Name".to_string()), Preferences::from_cookies(&old).name);
        let both = jar(&[("name", "Old Name".to_string()), (COOKIE, "name=New+Name".to_string())]);
        assert_eq!(Some("New Name".to_string()), Preferences::from_cookies(&both).name);
    }
}
