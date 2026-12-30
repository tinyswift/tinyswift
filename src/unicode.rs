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
const CONSONANT: u8 = 14;
const LINKER: u8 = 15;
const NON_JOINER: u8 = 16;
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
/// `pict_zwj`: `prev` is a ZWJ that follows Extended_Pictographic Extend*;
/// `linked`: `prev` ends an Indic consonant and its extenders, a linker among them.
fn is_break(prev: u8, next: u8, ri_odd: bool, pict_zwj: bool, linked: bool) -> bool {
    let (p, n) = (prev & 0x7F, next & 0x7F);
    match (p, n) {
        (CR, LF) => false,
        (CONTROL | CR | LF, _) | (_, CONTROL | CR | LF) => true,
        (L, L | V | LV | LVT) | (LV | V, V | T) | (LVT | T, T) => false,
        (_, EXTEND | LINKER | NON_JOINER | ZWJ | SPACING) | (PREPEND, _) => false,
        (ZWJ, _) if pict_zwj && next & EXT_PICT != 0 => false,
        (_, CONSONANT) if linked => false,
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
    let mut indic = 0; // 1 after an Indic consonant and extenders, 2 with a linker
    for (i, c) in s.char_indices() {
        let g = gcb(c as u32);
        if let Some(p) = prev
            && is_break(p, g, ri_count % 2 == 1, pict_zwj, indic == 2)
        {
            out.push(&s[start..i]);
            start = i;
        }
        pict_zwj = in_pict && g & 0x7F == ZWJ;
        in_pict = g & EXT_PICT != 0 || (in_pict && matches!(g, EXTEND | LINKER | NON_JOINER));
        indic = match g {
            CONSONANT => 1,
            LINKER if indic > 0 => 2,
            EXTEND | ZWJ => indic,
            _ => 0,
        };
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

static bool ts_gc_break(uint8_t prev, uint8_t next, bool ri_odd, bool pict_zwj, bool linked) {
    uint8_t p = prev & 0x7F, n = next & 0x7F;
    if (p == 1 && n == 2) return false;
    if (p == 1 || p == 2 || p == 3 || n == 1 || n == 2 || n == 3) return true;
    if (p == 9 && (n == 9 || n == 10 || n == 12 || n == 13)) return false;
    if ((p == 12 || p == 10) && (n == 10 || n == 11)) return false;
    if ((p == 13 || p == 11) && n == 11) return false;
    if (n == 4 || n == 5 || n == 8 || n >= 15 || p == 7) return false;
    if (p == 5 && pict_zwj && (next & 0x80)) return false;
    if (n == 14 && linked) return false;
    if (p == 6 && n == 6) return !ri_odd;
    return true;
}

/* Whether an Indic consonant and its extenders end with g: 1, or 2 with a
   linker among them, which joins the next consonant. */
static int ts_gc_indic(int indic, uint8_t g) {
    return g == 14 ? 1 : g == 15 && indic ? 2 : g == 4 || g == 5 ? indic : 0;
}

/* The end (byte index) of the grapheme cluster that starts at byte i. */
static int64_t ts_grapheme_end(const char *s, int64_t len, int64_t i) {
    /* Fast path: an ASCII character other than CR, followed by ASCII. */
    if ((unsigned char)s[i] < 0x80 && s[i] != '\r' && (i + 1 >= len || (unsigned char)s[i + 1] < 0x80)) return i + 1;
    int64_t j = i;
    uint8_t prev = ts_gcb(ts_utf8_next(s, len, &j));
    int ri = (prev & 0x7F) == 6, indic = ts_gc_indic(0, prev);
    bool in_pict = (prev & 0x80) != 0, pict_zwj = false;
    while (j < len) {
        int64_t k = j;
        uint8_t g = ts_gcb(ts_utf8_next(s, len, &k));
        if (ts_gc_break(prev, g, ri % 2 == 1, pict_zwj, indic == 2)) break;
        pict_zwj = in_pict && (g & 0x7F) == 5;
        in_pict = (g & 0x80) || (in_pict && (g == 4 || g >= 15));
        indic = ts_gc_indic(indic, g);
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

/* Where the next character c of s starts, from byte i on, or the end. */
static int64_t ts_find_char(ts_str s, int64_t i, ts_str c) {
    while (i < s->len) {
        int64_t j = ts_grapheme_end(s->data, s->len, i);
        if (j - i == c->len && memcmp(s->data + i, c->data, (size_t)c->len) == 0) return i;
        i = j;
    }
    return s->len;
}

/* The start of the scalar that has byte i, or i at the end. */
static int64_t ts_scalar_start(ts_str s, int64_t i) {
    if (i >= s->len) return i;
    while (i > 0 && ((unsigned char)s->data[i] & 0xC0) == 0x80) i--;
    return i;
}

/* The start of the grapheme cluster that ends at byte `end` (more than 0):
   back to a place that parts two clusters whatever is before it, and then
   forward, a cluster at a time. */
static int64_t ts_grapheme_start(ts_str s, int64_t end) {
    int64_t i = ts_scalar_start(s, end - 1), at = i;
    uint8_t next = ts_gcb(ts_utf8_next(s->data, s->len, &at));
    while (i > 0) {
        int64_t before = ts_scalar_start(s, i - 1);
        at = before;
        uint8_t g = ts_gcb(ts_utf8_next(s->data, s->len, &at));
        if (ts_gc_break(g, next, true, g == 5, g == 4 || g == 5 || g == 15)) break;
        i = before;
        next = g;
    }
    for (;;) {
        int64_t after = ts_grapheme_end(s->data, s->len, i);
        if (after >= end) return i;
        i = after;
    }
}

/* The start of the last grapheme cluster of s (s must not be empty). */
static int64_t ts_grapheme_last(ts_str s) { return ts_grapheme_start(s, s->len); }

/* Moves the end of s, to which b was just appended and which nothing else
   holds, to byte i. */
static void ts_str_move_end(ts_str s, int64_t i, ts_str b) {
    char *buf = (char *)(s + 1);
    memmove(buf + i + b->len, buf + i, (size_t)(s->len - b->len - i));
    memcpy(buf + i, b->data, (size_t)b->len);
}

/* The characters of s from byte i to byte j, and the one at byte i. */
static ts_str ts_substring(ts_str s, int64_t i, int64_t j) { return ts_str_new(s->data + i, j - i); }
static ts_str ts_char_at(ts_str s, int64_t i) { return ts_substring(s, i, ts_grapheme_end(s->data, s->len, i)); }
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
        assert_eq!(graphemes("नमस्ते"), ["न", "म", "स्ते"]);
        assert_eq!(graphemes("क्\u{200C}ष"), ["क्\u{200C}", "ष"]);
        assert_eq!(graphemes("\r\n!"), ["\r\n", "!"]);
        assert_eq!(graphemes("🇯🇵🇺🇸"), ["🇯🇵", "🇺🇸"]);
        assert_eq!(graphemes("👨‍👩‍👧!"), ["👨‍👩‍👧", "!"]);
        assert_eq!(graphemes("👍🏽"), ["👍🏽"]);
        assert_eq!(graphemes("한국"), ["한", "국"]);
        assert_eq!(graphemes("\u{1100}\u{1161}\u{11A8}"), ["\u{1100}\u{1161}\u{11A8}"]);
    }
}
