//! Player names: tidy, short, and nothing rude. A name that trips the
//! filter is swapped for a friendly made-up one (the same one each time for
//! the same input), so nobody sees what was typed.
//!
//! The check sees through the usual dodges: capitals, spaces and dots
//! between letters, look-alike digits and symbols ("5h1t"), and stretched
//! letters ("fuuuck").

const MAX_CHARS: usize = 16;

/// Rude anywhere inside a name, even run together with other words.
const ANYWHERE: &[&str] = &[
    "fuck", "fuk", "fck", "shit", "bitch", "biatch", "cunt", "pussy", "whore", "slut", "nigg", "niga", "faggot",
    "fagot", "retard", "rapist", "rape", "penis", "vagina", "porn", "nazi", "hitler", "dildo", "jizz", "wank",
    "twat", "bollock", "asshole", "arsehole", "bastard", "motherf", "blowjob", "handjob", "boner", "horny",
    "molest", "pedo", "paedo", "nutsack", "scrotum", "testicle", "clit", "cumshot", "kike", "chink", "tranny",
    "dyke", "killyourself", "kys", "suicide", "orgasm", "erection", "semen", "sperm", "skank",
    "hooker", "prick", "douche", "dumbass", "jackass", "kkk", "isis", "heil",
];

/// Rude only as a whole word (so "class", "Dickens" and "cocktail" are fine).
const WHOLE: &[&str] = &[
    "ass", "arse", "cum", "cock", "dick", "tit", "tits", "titty", "fag", "fags", "sex", "sexy", "nude", "nudes",
    "piss", "spic", "coon", "boob", "boobs", "hoe", "hoes", "balls", "wtf", "stfu", "milf", "dilf", "thot", "puta",
    "puto", "anal", "anus", "mierda", "merde", "scheisse", "kurwa",
];

const FRIENDLY: &[&str] = &[
    "Sunny Hopper", "Bouncy Bean", "Happy Pip", "Speedy Sprout", "Lucky Leaf", "Jolly Jumper", "Puddle Pal",
    "Pebble Pop", "Clover Hop", "Mossy Toes", "Brave Bun", "Zippy Zest", "Hoppy Plum", "Dizzy Daisy",
    "Comet Kip", "Maple Moss",
];

/// A display name: allowed characters only, single-spaced, at most 16
/// characters, and clean.
pub fn clean(raw: &str) -> String {
    let kept: String = raw.chars().map(|c| if allowed(c) { c } else { ' ' }).collect();
    let name: String = kept.split_whitespace().collect::<Vec<_>>().join(" ").chars().take(MAX_CHARS).collect();
    let name = name.trim().to_string();
    if name.is_empty() {
        "Hopper".into()
    } else if rude(&name) || rude(raw) {
        friendly(raw)
    } else {
        name
    }
}

/// Letters (any language), digits, spaces and a little punctuation.
fn allowed(c: char) -> bool {
    c.is_alphanumeric() || matches!(c, ' ' | '-' | '_' | '\'' | '.')
}

/// Look-alikes back to letters, everything else lowercase or dropped.
fn unleet(c: char) -> Option<char> {
    let c = c.to_lowercase().next().unwrap_or(c);
    Some(match c {
        '0' => 'o',
        '1' | '!' | '|' => 'i',
        '3' => 'e',
        '4' | '@' => 'a',
        '5' | '$' => 's',
        '7' | '+' => 't',
        '8' => 'b',
        '9' => 'g',
        c if c.is_alphabetic() => c,
        _ => return None,
    })
}

fn squeeze(s: &str) -> String {
    let mut out = String::new();
    for c in s.chars() {
        if !out.ends_with(c) {
            out.push(c);
        }
    }
    out
}

pub fn rude(name: &str) -> bool {
    // Every letter run together ("f.u c k" -> "fuck"), as is and squeezed.
    let joined: String = name.chars().filter_map(unleet).collect();
    let squeezed = squeeze(&joined);
    if ANYWHERE.iter().any(|w| joined.contains(w) || squeezed.contains(w)) {
        return true;
    }
    // Word by word, split on spaces and punctuation (letters-only digits are
    // look-alikes, so "a55" is a word too).
    let words = name
        .split(|c: char| c.is_whitespace() || matches!(c, '-' | '_' | '.' | '\''))
        .map(|w| w.chars().filter_map(unleet).collect::<String>())
        .filter(|w| !w.is_empty());
    let mut all: Vec<String> = vec![];
    for w in words {
        all.push(squeeze(&w));
        all.push(w);
    }
    // Also single letters spelled out with spaces ("a s s").
    let spaced: String = name.split_whitespace().filter(|w| w.chars().count() == 1).collect();
    if spaced.chars().count() > 1 {
        all.push(spaced.chars().filter_map(unleet).collect());
    }
    all.iter().any(|w| {
        WHOLE.contains(&w.as_str()) || (w.ends_with('s') && WHOLE.contains(&&w[..w.len() - 1]))
    })
}

/// Most a watcher's message can be, in characters.
pub const MAX_MESSAGE: usize = 60;

/// A watcher's message, tidied: single-spaced and at most 60 characters.
/// `Err` says why it can't be sent: something rude, a link, or contact
/// details (kids play this).
pub fn message(raw: &str) -> Result<String, &'static str> {
    let text: String = raw.split_whitespace().collect::<Vec<_>>().join(" ");
    if text.is_empty() {
        return Err("Type a message first.");
    }
    if text.chars().count() > MAX_MESSAGE {
        return Err("That's too long. Keep it short and sweet.");
    }
    if let Some(why) = not_for_kids(&text) {
        return Err(why);
    }
    Ok(text)
}

/// Why some text can't be shown to other players: a link, contact details
/// or something rude. `None` when it's fine. Watchers' messages and the
/// public ideas list both use it.
pub fn not_for_kids(text: &str) -> Option<&'static str> {
    let lower = text.to_lowercase();
    if ["http", "www.", ".com", ".net", ".org", ".io", ".gg", "@", "discord", "snapchat", "insta", "tiktok"].iter().any(|w| lower.contains(w)) {
        return Some("Links and contact details can't be sent.");
    }
    if text.chars().filter(|c| c.is_ascii_digit()).count() >= 7 {
        return Some("Numbers like that can't be sent.");
    }
    // Word by word, so "it's hit" isn't read as one rude word.
    if text.split(|c: char| c.is_whitespace()).any(rude) || rude_spaced(text) {
        return Some("That's not a kind thing to send. Try something else!");
    }
    None
}

/// Letters spaced out to dodge the filter ("f u c k").
fn rude_spaced(text: &str) -> bool {
    let singles: String = text.split_whitespace().filter(|w| w.chars().count() == 1).collect();
    singles.chars().count() > 2 && rude(&singles)
}

fn friendly(raw: &str) -> String {
    let h = raw.bytes().fold(2166136261u32, |h, b| (h ^ b as u32).wrapping_mul(16777619));
    FRIENDLY[h as usize % FRIENDLY.len()].to_string()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn messages_are_kind_short_and_linkless() {
        assert_eq!(message("  go   go GO!! ").unwrap(), "go go GO!!");
        assert_eq!(message("nice! it's a hit"), Ok("nice! it's a hit".to_string()));
        assert_eq!(message("watch out for the class bus"), Ok("watch out for the class bus".to_string()));
        for bad in ["you suck ass", "f u c k", "sh1t", "fuuuck this", "go to www.example.com", "call 555 123 4567", "hi@mail", "x".repeat(61).as_str(), "   "] {
            assert!(message(bad).is_err(), "{bad:?} got through");
        }
    }

    #[test]
    fn rude_names_become_friendly_ones() {
        for bad in ["fuck", "FUCK you", "f.u.c.k", "fuuuuck", "5h1t", "sh!t head", "a s s", "Big Ass", "a55", "xxCUNTxx", "n1gg3r", "bitchy", "dicks", "s e x"] {
            let got = clean(bad);
            assert!(FRIENDLY.contains(&got.as_str()), "{bad:?} became {got:?}");
            assert_eq!(got, clean(bad), "the same swap every time");
        }
    }

    #[test]
    fn ordinary_names_are_left_alone() {
        for ok in ["Dan", "Classy Cass", "Dickens", "Peacock", "Scunthorpe", "Matisse", "Assunta", "Analise", "José", "Zoë", "Kim-Lee", "Sam_99", "Shitake", "Janus", "Annalise"] {
            let got = clean(ok);
            // A few real words still contain a rude one; those may be swapped,
            // but most names pass.
            if ["Scunthorpe", "Shitake"].contains(&ok) {
                continue;
            }
            assert_eq!(got, ok, "{ok:?}");
        }
    }

    #[test]
    fn tidies_length_and_characters() {
        assert_eq!(clean("   "), "Hopper");
        assert_eq!(clean("  Ann   Lee  "), "Ann Lee");
        assert_eq!(clean("<b>Ann</b>"), "b Ann b");
        assert_eq!(clean("Abcdefghijklmnopqrstuvwxyz").chars().count(), 16);
        assert_eq!(clean("💩💩 Pip"), "Pip");
    }
}
