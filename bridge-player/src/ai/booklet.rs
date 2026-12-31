//! A booklet on a bidding system, written from its table alone: what every
//! call the table describes shows, a page for each stage of the auction, such
//! as the responses to an opening of one of a suit.  It is for learning a
//! system from its opening bids on, and for looking up an auction, such as
//! the responses to a strong 2♣.
//!
//! Nothing is simulated.  The booklet follows the table from the first call:
//! each call that an entry describes leads to the auctions after it, and a
//! player the table has nothing for passes.  A page would be far too long
//! with a line for each call of each auction, so calls that mean the same
//! share a line, and auctions that differ only in their suits are written as
//! one, as in "1X – 1Y – 2Y".

use crate::Tables;
use super::points_formula::{Sheet, SheetBody};
use super::{BiddingSystem, Convention, Explanation, Forcing};
use crate::Bid;
use bridge_deck::Suit;
use display_as::{format_as, with_template, DisplayAs, FormattedString, HTML};
use std::collections::BTreeMap;
use wording::Text;

mod notation;
mod page;
mod walk;

use page::Page;
use walk::{walk, Meanings, Node, Openings, Stage};

/// The name of a kind of call, written in words, with each suit that it
/// names shown as its symbol, as the rest of the booklet shows suits.
fn named(name: &str) -> FormattedString<HTML> {
    with_suit_symbols(format_as!(HTML, name).into_string())
}

/// Some HTML with each word outside its tags that names a suit changed to
/// that suit's symbol, as in "5+ hearts" to "5+ ♥".
fn with_suit_symbols(html: String) -> FormattedString<HTML> {
    let mut written = String::new();
    let mut word = String::new();
    let mut in_tag = false;
    let flush = |word: &mut String, written: &mut String| {
        let lower = word.to_lowercase();
        let suit = Suit::ALL
            .into_iter()
            .find(|suit| lower == suit.name() || lower == suit.name().trim_end_matches('s'));
        match suit {
            Some(suit) => written.push_str(&format_as!(HTML, suit).into_string()),
            None => written.push_str(word),
        }
        word.clear();
    };
    for c in html.chars() {
        if in_tag || !c.is_alphabetic() {
            flush(&mut word, &mut written);
            written.push(c);
            match c {
                '<' => in_tag = true,
                '>' => in_tag = false,
                _ => {}
            }
        } else {
            word.push(c);
        }
    }
    flush(&mut word, &mut written);
    FormattedString::from_formatted(written)
}

/// A chapter of the booklet: the bidding after some opening bids.
struct Part {
    id: String,
    title: Text,
    pages: Vec<Page>,
}

/// What partner needs to go on from an invitation that the judgement makes.
struct Invite {
    /// The auction, with the opponents passing.
    auction: FormattedString<HTML>,
    /// What its suit is, where the auction stands for several that differ
    /// only in it.
    suit: Option<FormattedString<HTML>>,
    game: FormattedString<HTML>,
    /// The least own count with which partner goes on.
    count: String,
    /// What is counted.
    counted: &'static str,
}

/// The booklet on the bidding system that `slug` names
/// ([`BiddingSystem::slug`]), as a page of HTML, for the browser to write: it
/// takes about a second.
#[wasm_bindgen::prelude::wasm_bindgen]
pub fn booklet(slug: &str) -> Option<String> {
    crate::utils::set_panic_hook();
    let system = BiddingSystem::ALL.into_iter().find(|system| system.slug() == slug)?;
    Some(format_as!(HTML, Booklet::new(system)).into_string())
}

/// A booklet on a bidding system.
pub struct Booklet {
    system: BiddingSystem,
    parts: Vec<Part>,
    /// What the table says about how it bids.
    explanations: Vec<Explanation>,
    /// What partner needs to go on from an invitation that the judgement
    /// makes.
    invites: Vec<Invite>,
    /// The points sheet, for a system whose robots weigh contested calls by
    /// it ([`Convention::Judged`]).
    points: Option<Sheet>,
}

#[with_template("[%" "%]" "booklet.html")]
impl DisplayAs<HTML> for Booklet {}

impl Booklet {
    /// The booklet on `system`.
    pub fn new(system: BiddingSystem) -> Self {
        let table = system.convention();
        let (nodes, others) = walk(&table);
        let meanings = Meanings::new(&table, others, &nodes);
        let openings = Openings::new(&meanings, &nodes);
        let mut stages: BTreeMap<Stage, Vec<&Node>> = BTreeMap::new();
        for node in &nodes {
            let stage = Stage::of(&node.history, &openings);
            stages.entry(stage).or_default().push(node);
        }
        let mut parts: Vec<Part> = Vec::new();
        for (stage, nodes) in stages {
            if nodes.iter().all(|node| node.described.is_empty()) {
                continue;
            }
            let (title, id) = stage.chapter(&openings);
            if parts.last().is_none_or(|part| part.id != id) {
                parts.push(Part {
                    id,
                    title,
                    pages: Vec::new(),
                });
            }
            let part = parts.last_mut().unwrap();
            let id = format!("{}-{}", part.id, stage.title().1);
            part.pages.push(Page::new(&meanings, stage, id, &nodes));
        }
        Booklet {
            system,
            parts,
            explanations: table.explanations().to_vec(),
            invites: invites(&table),
            points: table.judges().then(Sheet::new),
        }
    }
}

/// The invitations that the judgement makes of the kinds that people know:
/// 1NT – 2NT, and the opener's three of a major after a raise to two.  What
/// partner needs to go on is the middle of what their calls show, which
/// differs by seat, so it is said for first seat with the opponents passing.
/// The two majors share a line when they need the same.
fn invites(table: &Convention) -> Vec<Invite> {
    use bridge_deck::Suit::{Hearts, Spades};
    // A suit is coloured and its level is not.
    let suit = |suit: Suit| format_as!(HTML, suit).into_string();
    let html = |bid: Bid| match bid {
        Bid::Suit(level, trumps) => format!("{level}{}", suit(trumps)),
        bid => format_as!(HTML, bid).into_string(),
    };
    let write = |bids: &[Bid], with: &dyn Fn(Bid) -> String| {
        let calls: Vec<String> = bids
            .iter()
            .filter(|&&b| b != Bid::Pass)
            .map(|&b| with(b))
            .collect();
        html_text(calls.join(" – "))
    };
    let counted = |short: bool| match short {
        true => "high card points and short suits",
        false => "high card points",
    };
    let major = |bid: Bid| match bid {
        Bid::Suit(level, _) => format!("{level}M"),
        bid => html(bid),
    };
    let raise = |suit| {
        vec![
            Bid::Suit(1, suit),
            Bid::Pass,
            Bid::Suit(2, suit),
            Bid::Pass,
            Bid::Suit(3, suit),
        ]
    };
    // What each auction invites to, and whether it counts short suits, and the
    // count that partner needs.
    let found = |bids: &[Bid]| {
        let invitation = table.invitation_by(bids)?;
        let count = super::points_formula::in_eighths(invitation.threshold);
        Some((invitation.game, invitation.strain.is_some(), count))
    };
    let mut invites = Vec::new();
    let notrump = [Bid::NT(1), Bid::Pass, Bid::NT(2)];
    if let Some((game, short, count)) = found(&notrump) {
        let suit = None;
        invites.push(Invite {
            auction: write(&notrump, &html),
            suit,
            game: html_text(html(game)),
            count,
            counted: counted(short),
        });
    }
    let (hearts, spades) = (raise(Hearts), raise(Spades));
    match (found(&hearts), found(&spades)) {
        (Some((game, short, count)), Some((_, _, other))) if count == other => {
            invites.push(Invite {
                auction: write(&hearts, &major),
                suit: Some(html_text(format!("M is {} or {}", suit(Hearts), suit(Spades)))),
                game: html_text(major(game)),
                count,
                counted: counted(short),
            });
        }
        (hearts_found, spades_found) => {
            for (bids, found) in [(&hearts, hearts_found), (&spades, spades_found)] {
                if let Some((game, short, count)) = found {
                    invites.push(Invite {
                        auction: write(bids, &html),
                        suit: None,
                        game: html_text(html(game)),
                        count,
                        counted: counted(short),
                    });
                }
            }
        }
    }
    invites
}

/// Text that is already HTML.
fn html_text(text: String) -> FormattedString<HTML> {
    FormattedString::from_formatted(text)
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::collections::HashSet;
    use std::sync::OnceLock;

    /// The booklet on `system`, written once for all the tests, since
    /// writing one takes seconds in a debug build.
    fn html(system: BiddingSystem) -> &'static str {
        static WRITTEN: [OnceLock<String>; BiddingSystem::ALL.len()] =
            [const { OnceLock::new() }; BiddingSystem::ALL.len()];
        let which = BiddingSystem::ALL
            .iter()
            .position(|&s| s == system)
            .unwrap();
        WRITTEN[which].get_or_init(|| format_as!(HTML, Booklet::new(system)).into_string())
    }

    /// The text between each `before` and the next double quote.
    fn quoted<'a>(html: &'a str, before: &str) -> Vec<&'a str> {
        html.split(before)
            .skip(1)
            .map(|rest| rest.split('"').next().unwrap())
            .collect()
    }

    /// The page of `html` with this id.
    fn page<'a>(html: &'a str, id: &str) -> &'a str {
        let start = html
            .find(&format!("<section class=\"page\" id=\"{id}\">"))
            .unwrap_or_else(|| panic!("no page {id}"));
        let rest = &html[start..];
        &rest[..rest.find("</section>").unwrap()]
    }

    /// The words of the row of `page` whose meaning column starts with `name`.
    fn row(page: &str, name: &str) -> String {
        let row = page
            .split("<tr>")
            .find(|row| row.contains(&format!("<td class=\"meaning\">{name}")))
            .unwrap_or_else(|| panic!("no row {name} in {page}"));
        words(row)
    }

    /// The text of `html` without its tags.
    fn words(html: &str) -> String {
        let pieces = html.split('<').enumerate();
        let pieces = pieces.map(|(i, piece)| match piece.split_once('>') {
            Some((_tag, text)) if i > 0 => text,
            _ => piece,
        });
        pieces.collect()
    }

    #[test]
    fn every_link_goes_somewhere() {
        for system in BiddingSystem::ALL {
            let html = html(system);
            let ids = quoted(html, " id=\"");
            let unique: HashSet<&str> = ids.iter().copied().collect();
            assert_eq!(
                ids.len(),
                unique.len(),
                "{}: an id is used twice",
                system.name()
            );
            let links = quoted(html, " href=\"#");
            assert!(
                links.len() > 15,
                "{}: only {} links",
                system.name(),
                links.len()
            );
            for link in links {
                assert!(
                    unique.contains(link),
                    "{}: nothing has the id {link}",
                    system.name()
                );
            }
        }
    }

    #[test]
    fn the_same_booklet_every_time() {
        let again = format_as!(HTML, Booklet::new(BiddingSystem::Sheets)).into_string();
        assert!(html(BiddingSystem::Sheets) == again);
    }

    #[test]
    fn every_system_explains_cue_bids() {
        for system in BiddingSystem::ALL {
            let booklet = html(system);
            assert!(booklet.contains("<h3>Cue bids</h3>"), "{}", system.name());
            assert!(booklet.contains("A cue with a minor fit promises at least eight trumps"), "{}", system.name());
            let jacoby_cue = booklet
                .split("<tr>")
                .filter(|row| row.contains("<td class=\"meaning\">Cue bid"))
                .map(words)
                .find(|row| row.contains("2NT"))
                .unwrap_or_else(|| panic!("{}: no cue after Jacoby 2NT", system.name()));
            assert!(jacoby_cue.contains("first-round control"), "{}: {jacoby_cue}", system.name());
            if system != BiddingSystem::Sheets {
                let rebid = row(booklet, "Rebid after Jacoby 2NT");
                assert!(rebid.contains("2NT"), "{}: {rebid}", system.name());
                assert!(booklet.contains("Singleton or void"), "{}", system.name());
            }
            let signoff = booklet
                .split("<tr>")
                .filter(|row| row.contains("<td class=\"meaning\">Sign-off after a cue bid"))
                .map(words)
                .find(|row| row.contains("2NT"))
                .unwrap_or_else(|| panic!("{}: no sign-off after Jacoby 2NT", system.name()));
            assert!(signoff.contains("To play"), "{}: {signoff}", system.name());
            let returned = row(booklet, "Return cue");
            assert!(returned.contains("first-round control"), "{}: {returned}", system.name());
            let cues = booklet
                .split("<tr>")
                .filter(|row| row.contains("<td class=\"meaning\">Cue bid"))
                .map(words)
                .collect::<Vec<_>>()
                .join("\n");
            let raises: Vec<_> = cues
                .lines()
                .filter_map(|line| line.split(" – ").nth(1))
                .flat_map(|bids| bids.split('/'))
                .collect();
            for choices in [["2♠", "2M"], ["3♠", "3M"]] {
                assert!(
                    raises.iter().any(|bid| choices.contains(bid)),
                    "{}: {cues}",
                    system.name()
                );
            }
        }
    }

    /// The booklet is one small file, not a page for every auction.
    #[test]
    fn a_booklet_is_small() {
        for system in BiddingSystem::ALL {
            let html = html(system);
            let pages = html.matches("<section class=\"page\"").count();
            assert!(pages < 30, "{}: {pages} pages", system.name());
            // SAYC's is the biggest, with a stage for opener's rebid over
            // Jacoby 2NT and responder's cues after it.
            assert!(
                html.len() < 170_000,
                "{}: {} bytes",
                system.name(),
                html.len()
            );
        }
    }

    #[test]
    fn the_responses_to_a_strong_two_clubs() {
        let html = html(BiddingSystem::Sayc);
        assert!(
            html.contains("<a class=\"page\" href=\"#opened-2c-responses\">"),
            "the responses to 2♣ are not in the contents"
        );
        let responses = page(html, "opened-2c-responses");
        let weak = row(responses, "Weak response");
        assert!(weak.starts_with("2♣ – 2♦\n"), "{weak}");
        let strong = row(responses, "Strong response");
        assert!(strong.contains("game forcing"), "{strong}");
        page(html, "opened-2c-opener-rebid");
    }

    /// The judgement's conventions that belong to certain auctions are on
    /// the pages like any other, and say that the judgement decides.
    #[test]
    fn the_judgements_asks_are_on_the_pages() {
        for system in [BiddingSystem::Sayc, BiddingSystem::TwoOverOne] {
            let html = html(system);
            let gerber = row(page(html, "opened-1n-responses"), "Gerber");
            assert!(gerber.starts_with("1NT – 4♣\n"), "{gerber}");
            assert!(gerber.contains("forcing") && gerber.contains("Asks for aces: 4♦ 0 or 4"), "{gerber}");
            assert!(gerber.contains("any hand that expects to gain by it"), "{gerber}");
            let feature = row(page(html, "opened-2d-responses"), "Feature ask");
            assert!(feature.starts_with("2X – 2NT\n"), "{feature}");
            let answers = page(html, "opened-2d-opener-rebid");
            for (name, bid, shows) in [
                ("Minimum", "3X", "at most 8 high card points"),
                ("Feature", "3Y", "9+ high card points"),
                ("No feature", "3NT", "9+ high card points"),
            ] {
                let answer = row(answers, name);
                assert!(answer.starts_with(&format!("2X – 2NT – {bid}\n")), "{answer}");
                assert!(answer.contains(shows) && !answer.contains("expects to gain"), "{answer}");
            }
            // 4NT may come in any auction, so it is left to the explanation.
            assert!(!html.contains("<td class=\"meaning\">Blackwood") && !html.contains("<td class=\"meaning\">Key-card"), "{}", system.name());
        }
        // Sheets has neither, and its 2NT over a weak two is an entry.
        assert!(!html(BiddingSystem::Sheets).contains("<td class=\"meaning\">Gerber"));
    }

    #[test]
    fn opening_one_notrump() {
        let html = html(BiddingSystem::Sayc);
        let opening = row(page(html, "opening-bids"), "Opening 1NT");
        assert!(opening.contains("15–17 high card points"), "{opening}");
        let responses = page(html, "opened-1n-responses");
        let stayman = row(responses, "Stayman");
        assert!(stayman.starts_with("1NT – 2♣\n"), "{stayman}");
        row(responses, "Jacoby transfer");
    }

    /// Auctions that differ only in their suits are written once, with letters.
    #[test]
    fn suits_are_written_as_letters() {
        let html = html(BiddingSystem::Sayc);
        let responses = words(page(html, "opened-1c-responses"));
        assert!(responses.contains("\n1X – Pass\n"), "{responses}");
        // A single raise is the same over a double, which the auction says.
        assert!(
            responses.contains("\n1M – 2M or over (Dbl)\n"),
            "{responses}"
        );
    }

    /// The booklet prints what a table says about how it bids: the
    /// judgement's explanations, and in SAYC its asks, Gerber among them.
    #[test]
    fn a_table_explains_how_it_bids() {
        let sheets = html(BiddingSystem::Sheets);
        assert!(sheets.contains("<h3>Passing, bidding and competing</h3>"));
        // The judgement's defence against their game, worded from its lines.
        let defence = words(&sheets[sheets.find("<h3>Against their game: defence points</h3>").expect("no defence points")..]);
        assert!(defence.contains("with 22 defence points you set them half the time"), "{defence}");
        let html = html(BiddingSystem::Sayc);
        let natural = words(&html[html.find("<h2 id=\"natural\">").expect("no natural bids")..]);
        assert!(natural.contains("Passing, bidding and competing\n"), "{natural}");
        assert!(natural.contains("asks for aces instead, by Gerber"), "{natural}");
    }

    /// A suit is always its coloured symbol, whether the booklet wrote it, the
    /// legend or a label, and only the suit of a bid is coloured, never its
    /// level.
    #[test]
    fn suits_are_formatted_the_same_everywhere() {
        for system in BiddingSystem::ALL {
            let html = html(system);
            let mut plain = html.to_string();
            for suit in Suit::ALL {
                plain = plain.replace(&format_as!(HTML, suit).into_string(), "");
            }
            let loose = plain.matches(['♣', '♦', '♥', '♠']).count();
            assert_eq!(0, loose, "{}: suits that are not coloured", system.name());
            for suit in Suit::ALL {
                for level in 1..=7 {
                    let level = format!("<span class=\"{}\">{level}</span>", suit.name());
                    assert!(!html.contains(&level), "{}: {level}", system.name());
                }
            }
            for word in [" hcp", "high-card"] {
                assert!(!words(html).contains(word), "{}: {word}", system.name());
            }
            let text = words(html.split_once("</style>").expect("a style").1);
            for suit in Suit::ALL {
                let name = suit.name().trim_end_matches('s');
                if let Some(found) = text.find(name) {
                    let near = &text[found.saturating_sub(20)..(found + 20).min(text.len())];
                    panic!("{}: a suit written as a word: {near}", system.name());
                }
            }
        }
    }

    /// The browser asks for a booklet by its system's slug.
    #[test]
    fn a_booklet_is_written_for_its_slug() {
        let html = booklet(BiddingSystem::Sayc.slug()).expect("SAYC has a booklet");
        assert!(html.contains("<title>SAYC bidding booklet</title>"));
        assert!(html.contains("<section class=\"page\" id=\"opening-bids\">"));
        assert_eq!(None, booklet("no-such-system"));
    }

    /// Writes each system's booklet to `{BOOKLET_DIR}/{slug}.html`, to look at.
    #[test]
    #[ignore]
    fn write_booklets() {
        let dir = std::env::var("BOOKLET_DIR").expect("set BOOKLET_DIR");
        for system in BiddingSystem::ALL {
            let start = std::time::Instant::now();
            let booklet = Booklet::new(system);
            let pages = booklet.parts.iter().flat_map(|part| &part.pages);
            let pages: Vec<usize> = pages.map(|page| page.rows.len()).collect();
            let html = format_as!(HTML, booklet).into_string();
            println!(
                "{}: {} pages, {} lines, {} bytes in {:?}",
                system.name(),
                pages.len(),
                pages.iter().sum::<usize>(),
                html.len(),
                start.elapsed()
            );
            std::fs::write(format!("{dir}/{}.html", system.slug()), html).unwrap();
        }
    }
}
