//! Extended grapheme clusters (UAX #29), as Swift's `Character` uses them,
//! and the C runtime that implements them in generated programs.

use crate::unicode_tables::{CHAR_PROPS, DECOMPOSITIONS, GRAPHEME_BREAK, NORMALIZATION};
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

/// C code for looking up scalars, which the other parts use.
pub fn c_scalar_runtime() -> String {
    C_SCALARS.to_string()
}

/// C code for strings that are equal but encoded differently.
pub fn c_normal_runtime() -> String {
    let mut s = String::from("#define TS_NORMAL 1\n");
    s.push_str(&c_table("ts_normal_table", NORMALIZATION));
    s.push_str("static const uint64_t ts_decompositions[] = {\n");
    for (i, w) in DECOMPOSITIONS.iter().enumerate() {
        write!(s, "0x{w:X}u,").unwrap();
        if i % 6 == 5 {
            s.push('\n');
        }
    }
    s.push_str("\n};\n");
    s.push_str(C_NORMAL);
    s
}

/// C code for grapheme segmentation (`count`, iteration, `Character`).
pub fn c_grapheme_runtime() -> String {
    let mut s = String::from("/* ---- Unicode: extended grapheme clusters (UAX #29) ---- */\n");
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

const C_SCALARS: &str = r#"typedef struct { uint32_t lo, hi; uint8_t v; } ts_urange;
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
"#;

const C_NORMAL: &str = r##"/* ---- Unicode: canonical equivalence (UAX #15) ---- */

/* 0 for a scalar that stays as it is in NFC, whatever is before it and
   unless something joins it: else its combining class, or 255. */
static uint8_t ts_unsettled(uint32_t cp) {
    if (cp >= 0x3040 && cp < 0x3100) return cp == 0x3099 || cp == 0x309A ? 8 : 0;
    if (cp < 0x300 || (cp >= 0x3400 && cp < 0xA000) || (cp >= 0xAC00 && cp <= 0xD7A3)) return 0;
    return ts_ulookup(ts_normal_table, (int64_t)(sizeof ts_normal_table / sizeof *ts_normal_table), cp);
}

static int ts_combining(uint32_t cp) {
    uint8_t v = ts_unsettled(cp);
    return v == 255 ? 0 : v;
}

#define TS_DECOMPOSITIONS ((int64_t)(sizeof ts_decompositions / sizeof *ts_decompositions))

/* Adds the scalars that cp stands for to buf, which has n. */
static int ts_decompose(uint32_t cp, uint32_t *buf, int n) {
    if (cp >= 0xAC00 && cp <= 0xD7A3) {
        uint32_t s = cp - 0xAC00;
        buf[n++] = 0x1100 + s / 588;
        buf[n++] = 0x1161 + s % 588 / 28;
        if (s % 28) buf[n++] = 0x11A7 + s % 28;
        return n;
    }
    int64_t lo = 0, hi = cp < 0xC0 ? -1 : TS_DECOMPOSITIONS - 1;
    while (lo <= hi) {
        int64_t mid = (lo + hi) / 2;
        uint64_t w = ts_decompositions[mid];
        uint32_t c = w & 0x1FFFFF, b = (w >> 42) & 0x1FFFFF;
        if (c < cp) lo = mid + 1;
        else if (c > cp) hi = mid - 1;
        else {
            n = ts_decompose((w >> 21) & 0x1FFFFF, buf, n);
            return b ? ts_decompose(b, buf, n) : n;
        }
    }
    buf[n++] = cp;
    return n;
}

/* The scalar for a followed by b, or 0. */
static uint32_t ts_compose(uint32_t a, uint32_t b) {
    if (a >= 0x1100 && a < 0x1113 && b >= 0x1161 && b < 0x1176) return 0xAC00 + ((a - 0x1100) * 21 + b - 0x1161) * 28;
    if (a >= 0xAC00 && a <= 0xD7A3 && (a - 0xAC00) % 28 == 0 && b > 0x11A7 && b < 0x11C3) return a + b - 0x11A7;
    uint64_t w = (uint64_t)a | (uint64_t)b << 21;
    for (int64_t i = 0; i < TS_DECOMPOSITIONS; i++)
        if (ts_decompositions[i] >> 21 == w) return ts_decompositions[i] & 0x1FFFFF;
    return 0;
}

/* The scalars of a text in NFC, a few at a time. (In a run of more than 60
   scalars that combine, only neighbors do.) */
typedef struct { const char *p; int64_t len, i; int n, k; uint32_t buf[72]; } ts_nfc;
static int64_t ts_nfc_next(ts_nfc *s) {
    if (s->k < s->n) return s->buf[s->k++];
    if (s->i >= s->len) return -1;
    uint32_t c = ts_utf8_next(s->p, s->len, &s->i);
    int64_t j = s->i;
    if (!ts_unsettled(c) && (j >= s->len || (unsigned char)s->p[j] < 0xCC || !ts_unsettled(ts_utf8_next(s->p, s->len, &j))))
        return c;
    uint32_t *b = s->buf;
    int n = ts_decompose(c, b, 0);
    while (s->i < s->len && n < 60) {
        j = s->i;
        c = ts_utf8_next(s->p, s->len, &j);
        if (!ts_unsettled(c)) break;
        n = ts_decompose(c, b, n);
        s->i = j;
    }
    for (int i = 1; i < n; i++) {
        c = b[i];
        int k = i, cc = ts_combining(c);
        for (; cc && k > 0 && ts_combining(b[k - 1]) > cc; k--) b[k] = b[k - 1];
        b[k] = c;
    }
    int start = -1, w = 0, last = 0;
    for (int i = 0; i < n; i++) {
        c = b[i];
        int cc = ts_combining(c);
        if (start >= 0 && (w - 1 == start || (last && last < cc))) {
            uint32_t made = ts_compose(b[start], c);
            if (made) {
                b[start] = made;
                continue;
            }
        }
        if (!cc) start = w;
        last = cc;
        b[w++] = c;
    }
    s->n = w;
    s->k = 1;
    return b[0];
}

static bool ts_inside_scalar(const char *p, int64_t len, int64_t i) { return i < len && ((unsigned char)p[i] & 0xC0) == 0x80; }

/* Compares two texts in NFC. They first differ at byte i, or one ends. */
static int ts_compare_texts(const char *a, int64_t an, const char *b, int64_t bn, int64_t i) {
    while (i > 0 && (ts_inside_scalar(a, an, i) || ts_inside_scalar(b, bn, i))) i--;
    int64_t p = i, q = i;
    int64_t x = p < an ? (int64_t)ts_utf8_next(a, an, &p) : -1, y = q < bn ? (int64_t)ts_utf8_next(b, bn, &q) : -1;
    if ((x < 0 || !ts_unsettled((uint32_t)x)) && (y < 0 || !ts_unsettled((uint32_t)y))
        && (p >= an || !ts_unsettled(ts_utf8_next(a, an, &p))) && (q >= bn || !ts_unsettled(ts_utf8_next(b, bn, &q))))
        return x < y ? -1 : x > y;
    /* From the last scalar that nothing before it can join. */
    while (i > 0) {
        i--;
        while (i > 0 && ts_inside_scalar(a, an, i)) i--;
        p = i;
        if (!ts_unsettled(ts_utf8_next(a, an, &p))) break;
    }
    ts_nfc s = { a, an, i, 0, 0, { 0 } }, t = { b, bn, i, 0, 0, { 0 } };
    for (;;) {
        x = ts_nfc_next(&s);
        y = ts_nfc_next(&t);
        if (x != y) return x < y ? -1 : 1;
        if (x < 0) return 0;
    }
}

static bool ts_is_nfc(const char *p, int64_t n) {
    for (int64_t i = 0; i < n;) {
        if ((unsigned char)p[i] < 0xCC) i++;
        else if (ts_unsettled(ts_utf8_next(p, n, &i))) return false;
    }
    return true;
}
"##;

const C_GRAPHEME: &str = r#"
static uint8_t ts_gcb(uint32_t cp) {
    if (cp >= 0xAC00 && cp <= 0xD7A3) return (cp - 0xAC00) % 28 == 0 ? 12 : 13;
    return ts_ulookup(ts_gcb_table, (int64_t)(sizeof ts_gcb_table / sizeof *ts_gcb_table), cp);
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

/* The one-character strings of ASCII: like literals, they are never counted
   or freed, so walking over plain text allocates nothing. */
#define TS_T1(c) (c), 0
#define TS_T4(c) TS_T1(c), TS_T1((c) + 1), TS_T1((c) + 2), TS_T1((c) + 3)
#define TS_T16(c) TS_T4(c), TS_T4((c) + 4), TS_T4((c) + 8), TS_T4((c) + 12)
static const char ts_ascii_text[256] = {
    TS_T16(0), TS_T16(16), TS_T16(32), TS_T16(48), TS_T16(64), TS_T16(80), TS_T16(96), TS_T16(112)};
#define TS_A1(c) { { -1, NULL }, 1, ts_ascii_text + 2 * (c), 0 }
#define TS_A4(c) TS_A1(c), TS_A1((c) + 1), TS_A1((c) + 2), TS_A1((c) + 3)
#define TS_A16(c) TS_A4(c), TS_A4((c) + 4), TS_A4((c) + 8), TS_A4((c) + 12)
static ts_string ts_ascii[128] = {
    TS_A16(0), TS_A16(16), TS_A16(32), TS_A16(48), TS_A16(64), TS_A16(80), TS_A16(96), TS_A16(112)};

static inline ts_str ts_char_new(const char *data, int64_t len) {
#ifdef TS_DEBUG_ARC
    /* (Counted, as every back end counts them.) */
    return ts_str_new(data, len);
#else
    unsigned char c = (unsigned char)data[0];
    return len == 1 && c < 0x80 ? &ts_ascii[c] : ts_str_new(data, len);
#endif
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
        if (ts_same_text(s->data + i, j - i, c->data, c->len)) return i;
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
static ts_str ts_char_at(ts_str s, int64_t i) { return ts_char_new(s->data + i, ts_grapheme_end(s->data, s->len, i) - i); }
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
