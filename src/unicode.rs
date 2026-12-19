//! Extended grapheme clusters (UAX #29), as Swift's `Character` uses them,
//! and the C runtime that implements them in generated programs.

use crate::unicode_tables::{CHAR_PROPS, GRAPHEME_BREAK};
use std::fmt::Write;

// Grapheme_Cluster_Break values (see scripts/gen_unicode.py).
const CR: u8 = 1;
const LF: u8 = 2;
const CONTROL: u8 = 3;
const EXTEND: u8 = 4;
const ZWJ: u8 = 5;
const RI: u8 = 6;
const PREPEND: u8 = 7;
const SPACING: u8 = 8;
const L: u8 = 9;
const V: u8 = 10;
const T: u8 = 11;
const LV: u8 = 12;
const LVT: u8 = 13;
const EXT_PICT: u8 = 0x80;

fn lookup(table: &[(u32, u32, u8)], cp: u32) -> u8 {
    match table.binary_search_by(|&(lo, hi, _)| {
        if hi < cp {
            std::cmp::Ordering::Less
        } else if lo > cp {
            std::cmp::Ordering::Greater
        } else {
            std::cmp::Ordering::Equal
        }
    }) {
        Ok(i) => table[i].2,
        Err(_) => 0,
    }
}

/// The Grapheme_Cluster_Break value of `cp`, with the Extended_Pictographic bit.
fn gcb(cp: u32) -> u8 {
    if (0xAC00..=0xD7A3).contains(&cp) {
        return if (cp - 0xAC00).is_multiple_of(28) { LV } else { LVT };
    }
    lookup(GRAPHEME_BREAK, cp)
}

/// Whether there is a grapheme cluster boundary between `prev` and `next`.
/// `ri_odd`: an odd number of regional indicators precede `next`;
/// `pict_zwj`: `prev` is a ZWJ that follows Extended_Pictographic Extend*.
fn is_break(prev: u8, next: u8, ri_odd: bool, pict_zwj: bool) -> bool {
    let (p, n) = (prev & 0x7F, next & 0x7F);
    match (p, n) {
        (CR, LF) => false,
        (CONTROL | CR | LF, _) | (_, CONTROL | CR | LF) => true,
        (L, L | V | LV | LVT) | (LV | V, V | T) | (LVT | T, T) => false,
        (_, EXTEND | ZWJ | SPACING) | (PREPEND, _) => false,
        (ZWJ, _) if pict_zwj && next & EXT_PICT != 0 => false,
        (RI, RI) => !ri_odd,
        _ => true,
    }
}

/// Splits `s` into extended grapheme clusters.
pub fn graphemes(s: &str) -> Vec<&str> {
    let mut out = Vec::new();
    let mut start = 0;
    let mut prev: Option<u8> = None;
    let mut ri_count = 0;
    let mut in_pict = false; // after Extended_Pictographic Extend*
    let mut pict_zwj = false;
    for (i, c) in s.char_indices() {
        let g = gcb(c as u32);
        if let Some(p) = prev
            && is_break(p, g, ri_count % 2 == 1, pict_zwj)
        {
            out.push(&s[start..i]);
            start = i;
        }
        pict_zwj = in_pict && g & 0x7F == ZWJ;
        in_pict = g & EXT_PICT != 0 || (in_pict && g & 0x7F == EXTEND);
        ri_count = if g & 0x7F == RI { ri_count + 1 } else { 0 };
        prev = Some(g);
    }
    if start < s.len() {
        out.push(&s[start..]);
    }
    out
}

fn c_table(name: &str, rows: &[(u32, u32, u8)]) -> String {
    let mut s = format!("static const ts_urange {name}[] = {{\n");
    for (i, (lo, hi, v)) in rows.iter().enumerate() {
        write!(s, "{{0x{lo:X},0x{hi:X},{v}}},").unwrap();
        if i % 6 == 5 {
            s.push('\n');
        }
    }
    s.push_str("\n};\n");
    s
}

/// C code for grapheme segmentation (`count`, iteration, `Character`).
pub fn c_grapheme_runtime() -> String {
    let mut s = String::from(
        "/* ---- Unicode: extended grapheme clusters (UAX #29) ---- */\n\
         typedef struct { uint32_t lo, hi; uint8_t v; } ts_urange;\n",
    );
    s.push_str(&c_table("ts_gcb_table", GRAPHEME_BREAK));
    s.push_str(C_GRAPHEME);
    s
}

/// C code for `Character` properties such as `isLetter`.
pub fn c_props_runtime() -> String {
    let mut s = c_table("ts_cprop_table", CHAR_PROPS);
    s.push_str(C_PROPS);
    s
}

const C_GRAPHEME: &str = r#"
static uint8_t ts_ulookup(const ts_urange *t, int64_t n, uint32_t cp) {
    int64_t lo = 0, hi = n - 1;
    while (lo <= hi) {
        int64_t mid = (lo + hi) / 2;
        if (t[mid].hi < cp) lo = mid + 1;
        else if (t[mid].lo > cp) hi = mid - 1;
        else return t[mid].v;
    }
    return 0;
}

static uint8_t ts_gcb(uint32_t cp) {
    if (cp >= 0xAC00 && cp <= 0xD7A3) return (cp - 0xAC00) % 28 == 0 ? 12 : 13;
    return ts_ulookup(ts_gcb_table, (int64_t)(sizeof ts_gcb_table / sizeof *ts_gcb_table), cp);
}

/* Decodes the UTF-8 scalar at s[*i] and advances *i. */
static uint32_t ts_utf8_next(const char *s, int64_t len, int64_t *i) {
    const unsigned char *p = (const unsigned char *)s + *i;
    uint32_t c = p[0];
    int n = c < 0x80 ? 1 : c < 0xE0 ? 2 : c < 0xF0 ? 3 : 4;
    if (*i + n > len) n = 1;
    if (n == 2) c = ((c & 0x1F) << 6) | (p[1] & 0x3F);
    else if (n == 3) c = ((c & 0x0F) << 12) | ((p[1] & 0x3F) << 6) | (p[2] & 0x3F);
    else if (n == 4) c = ((c & 0x07) << 18) | ((p[1] & 0x3F) << 12) | ((p[2] & 0x3F) << 6) | (p[3] & 0x3F);
    *i += n;
    return c;
}

static bool ts_gc_break(uint8_t prev, uint8_t next, bool ri_odd, bool pict_zwj) {
    uint8_t p = prev & 0x7F, n = next & 0x7F;
    if (p == 1 && n == 2) return false;
    if (p == 1 || p == 2 || p == 3 || n == 1 || n == 2 || n == 3) return true;
    if (p == 9 && (n == 9 || n == 10 || n == 12 || n == 13)) return false;
    if ((p == 12 || p == 10) && (n == 10 || n == 11)) return false;
    if ((p == 13 || p == 11) && n == 11) return false;
    if (n == 4 || n == 5 || n == 8 || p == 7) return false;
    if (p == 5 && pict_zwj && (next & 0x80)) return false;
    if (p == 6 && n == 6) return !ri_odd;
    return true;
}

/* The end (byte index) of the grapheme cluster that starts at byte i. */
static int64_t ts_grapheme_end(const char *s, int64_t len, int64_t i) {
    /* Fast path: an ASCII character other than CR, followed by ASCII. */
    if ((unsigned char)s[i] < 0x80 && s[i] != '\r' && (i + 1 >= len || (unsigned char)s[i + 1] < 0x80)) return i + 1;
    int64_t j = i;
    uint8_t prev = ts_gcb(ts_utf8_next(s, len, &j));
    int ri = (prev & 0x7F) == 6;
    bool in_pict = (prev & 0x80) != 0, pict_zwj = false;
    while (j < len) {
        int64_t k = j;
        uint8_t g = ts_gcb(ts_utf8_next(s, len, &k));
        if (ts_gc_break(prev, g, ri % 2 == 1, pict_zwj)) break;
        pict_zwj = in_pict && (g & 0x7F) == 5;
        in_pict = (g & 0x80) || (in_pict && (g & 0x7F) == 4);
        ri = (g & 0x7F) == 6 ? ri + 1 : 0;
        prev = g;
        j = k;
    }
    return j;
}

/* Number of grapheme clusters (Swift's `String.count`). */
static int64_t ts_str_count(ts_str s) {
    int64_t n = 0;
    for (int64_t i = 0; i < s->len; i = ts_grapheme_end(s->data, s->len, i)) n++;
    return n;
}

/* The start of the last grapheme cluster of s (s must not be empty). */
static int64_t ts_grapheme_last(ts_str s) {
    int64_t i = 0, last = 0;
    while (i < s->len) {
        last = i;
        i = ts_grapheme_end(s->data, s->len, i);
    }
    return last;
}
"#;

const C_PROPS: &str = r#"
static uint8_t ts_cprops(ts_str c) {
    int64_t i = 0;
    uint32_t cp = ts_utf8_next(c->data, c->len, &i);
    if (cp < 0x80) {
        if ((cp | 32) >= 'a' && (cp | 32) <= 'z') return cp <= 'Z' ? 1 | 4 : 1 | 8;
        if (cp >= '0' && cp <= '9') return 2;
        if ((cp >= 0x21 && cp <= 0x2F && cp != '$' && cp != '+') || (cp >= 0x3A && cp <= 0x40 && cp != '<' && cp != '=' && cp != '>') ||
            (cp >= 0x5B && cp <= 0x60 && cp != '^' && cp != '`') || cp == '{' || cp == '}')
            return 16;
        return 0;
    }
    return ts_ulookup(ts_cprop_table, (int64_t)(sizeof ts_cprop_table / sizeof *ts_cprop_table), cp);
}

static bool ts_char_is_whitespace(ts_str c) {
    int64_t i = 0;
    uint32_t cp = ts_utf8_next(c->data, c->len, &i);
    return (cp >= 0x09 && cp <= 0x0D) || cp == 0x20 || cp == 0x85 || cp == 0xA0 || cp == 0x1680 ||
           (cp >= 0x2000 && cp <= 0x200A) || cp == 0x2028 || cp == 0x2029 || cp == 0x202F || cp == 0x205F ||
           cp == 0x3000;
}
"#;

#[cfg(test)]
mod tests {
    use super::graphemes;

    #[test]
    fn clusters() {
        assert_eq!(graphemes("abc"), ["a", "b", "c"]);
        assert_eq!(graphemes("e\u{301}x"), ["e\u{301}", "x"]);
        assert_eq!(graphemes("\r\n!"), ["\r\n", "!"]);
        assert_eq!(graphemes("🇯🇵🇺🇸"), ["🇯🇵", "🇺🇸"]);
        assert_eq!(graphemes("👨‍👩‍👧!"), ["👨‍👩‍👧", "!"]);
        assert_eq!(graphemes("👍🏽"), ["👍🏽"]);
        assert_eq!(graphemes("한국"), ["한", "국"]);
        assert_eq!(graphemes("\u{1100}\u{1161}\u{11A8}"), ["\u{1100}\u{1161}\u{11A8}"]);
    }
}
