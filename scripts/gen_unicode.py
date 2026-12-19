#!/usr/bin/env python3
"""Generates src/unicode_tables.rs from Python's unicodedata module.

Run: python3 scripts/gen_unicode.py > src/unicode_tables.rs

Grapheme_Cluster_Break values are derived from general categories as UAX #29
defines them (plus the short hand-written lists below), and
Extended_Pictographic comes from the emoji ranges listed here. This keeps the
build offline and dependency-free.
"""
import unicodedata as u
import sys

# Grapheme_Cluster_Break property values (must match src/unicode.rs).
OTHER, CR, LF, CONTROL, EXTEND, ZWJ, RI, PREPEND, SPACING, L, V, T, LV, LVT = range(14)
EXT_PICT = 0x80  # flag bit

PREPEND_CPS = [(0x0600, 0x0605), (0x06DD, 0x06DD), (0x070F, 0x070F), (0x0890, 0x0891), (0x08E2, 0x08E2),
               (0x0D4E, 0x0D4E), (0x110BD, 0x110BD), (0x110CD, 0x110CD), (0x111C2, 0x111C3),
               (0x1193F, 0x1193F), (0x11941, 0x11941), (0x11A3A, 0x11A3A), (0x11A84, 0x11A89),
               (0x11D46, 0x11D46), (0x11F02, 0x11F02)]
# Spacing combining marks that are Extend rather than SpacingMark.
MC_EXTEND = [0x09BE, 0x09D7, 0x0B3E, 0x0B57, 0x0BBE, 0x0BD7, 0x0CC2, 0x0CD5, 0x0CD6, 0x0D3E, 0x0D57,
             0x0DCF, 0x0DDF, 0x1B35, 0x302E, 0x302F, 0x1133E, 0x11357, 0x114B0, 0x114BD, 0x115AF,
             0x11930, 0x1D165, 0x1D16E, 0x1D16F, 0x1D170, 0x1D171, 0x1D172]
# Spacing combining marks that are neither (they do not extend a cluster).
MC_OTHER = set([0x102B, 0x102C, 0x1038, 0x1062, 0x1063, 0x1064, 0x1067, 0x1068, 0x1069, 0x106A, 0x106B,
                0x106C, 0x106D, 0x1083, 0x1087, 0x1088, 0x1089, 0x108A, 0x108B, 0x108C, 0x108F, 0x109A,
                0x109B, 0x109C, 0x1A61, 0x1A63, 0x1A64, 0xAA7B, 0xAA7D, 0x11720, 0x11721])
EXT_PICT_RANGES = [
    (0x00A9, 0x00A9), (0x00AE, 0x00AE), (0x203C, 0x203C), (0x2049, 0x2049), (0x2122, 0x2122),
    (0x2139, 0x2139), (0x2194, 0x2199), (0x21A9, 0x21AA), (0x231A, 0x231B), (0x2328, 0x2328),
    (0x2388, 0x2388), (0x23CF, 0x23CF), (0x23E9, 0x23F3), (0x23F8, 0x23FA), (0x24C2, 0x24C2),
    (0x25AA, 0x25AB), (0x25B6, 0x25B6), (0x25C0, 0x25C0), (0x25FB, 0x25FE), (0x2600, 0x2605),
    (0x2607, 0x2612), (0x2614, 0x2685), (0x2690, 0x2705), (0x2708, 0x2712), (0x2714, 0x2714),
    (0x2716, 0x2716), (0x271D, 0x271D), (0x2721, 0x2721), (0x2728, 0x2728), (0x2733, 0x2734),
    (0x2744, 0x2744), (0x2747, 0x2747), (0x274C, 0x274C), (0x274E, 0x274E), (0x2753, 0x2755),
    (0x2757, 0x2757), (0x2763, 0x2767), (0x2795, 0x2797), (0x27A1, 0x27A1), (0x27B0, 0x27B0),
    (0x27BF, 0x27BF), (0x2934, 0x2935), (0x2B05, 0x2B07), (0x2B1B, 0x2B1C), (0x2B50, 0x2B50),
    (0x2B55, 0x2B55), (0x3030, 0x3030), (0x303D, 0x303D), (0x3297, 0x3297), (0x3299, 0x3299),
    (0x1F000, 0x1F0FF), (0x1F10D, 0x1F10F), (0x1F12F, 0x1F12F), (0x1F16C, 0x1F171), (0x1F17E, 0x1F17F),
    (0x1F18E, 0x1F18E), (0x1F191, 0x1F19A), (0x1F1AD, 0x1F1E5), (0x1F201, 0x1F20F), (0x1F21A, 0x1F21A),
    (0x1F22F, 0x1F22F), (0x1F232, 0x1F23A), (0x1F23C, 0x1F23F), (0x1F249, 0x1F3FA), (0x1F400, 0x1F53D),
    (0x1F546, 0x1F64F), (0x1F680, 0x1F6FF), (0x1F774, 0x1F77F), (0x1F7D5, 0x1F7FF), (0x1F80C, 0x1F80F),
    (0x1F848, 0x1F84F), (0x1F85A, 0x1F85F), (0x1F888, 0x1F88F), (0x1F8AE, 0x1F8FF), (0x1F90C, 0x1F93A),
    (0x1F93C, 0x1F945), (0x1F947, 0x1FAFF), (0x1FC00, 0x1FFFD),
]


def in_ranges(cp, rs):
    return any(lo <= cp <= hi for lo, hi in rs)


def gcb(cp):
    c = chr(cp)
    cat = u.category(c)
    if cp == 0x0D:
        return CR
    if cp == 0x0A:
        return LF
    if cp == 0x200D:
        return ZWJ
    if 0x1F1E6 <= cp <= 0x1F1FF:
        return RI
    if in_ranges(cp, PREPEND_CPS):
        return PREPEND
    if cat in ('Mn', 'Me') or cp == 0x200C or cp in MC_EXTEND or 0xE0020 <= cp <= 0xE007F \
            or 0x1F3FB <= cp <= 0x1F3FF or cp in (0xFF9E, 0xFF9F):
        return EXTEND
    if cat in ('Cc', 'Cf', 'Zl', 'Zp') or (0xE0000 <= cp <= 0xE0FFF and cat == 'Cn'):
        return CONTROL
    if cat == 'Mc' and cp not in MC_OTHER:
        return SPACING
    if cp in (0x0E33, 0x0EB3):
        return SPACING
    if 0x1100 <= cp <= 0x115F or 0xA960 <= cp <= 0xA97C:
        return L
    if 0x1160 <= cp <= 0x11A7 or 0xD7B0 <= cp <= 0xD7C6:
        return V
    if 0x11A8 <= cp <= 0x11FF or 0xD7CB <= cp <= 0xD7FB:
        return T
    # Hangul syllables (U+AC00-U+D7A3, LV or LVT) are computed in code.
    return OTHER


def props(cp):
    cat = u.category(chr(cp))
    b = 0
    if cat[0] == 'L':
        b |= 1
    if cat[0] == 'N':
        b |= 2
    if cat == 'Lu' or cat == 'Lt':
        b |= 4
    if cat == 'Ll':
        b |= 8
    if cat[0] == 'P':
        b |= 16
    return b


def table(f, start=0x80):
    out = []
    prev = None
    lo = start
    for cp in range(start, 0x110000):
        v = 0 if 0xD800 <= cp <= 0xDFFF else f(cp)
        if v != prev:
            if prev:
                out.append((lo, cp - 1, prev))
            lo, prev = cp, v
    if prev:
        out.append((lo, 0x10FFFF, prev))
    return out


def emit(name, doc, rows):
    w = sys.stdout.write
    w(f"/// {doc}\npub const {name}: &[(u32, u32, u8)] = &[\n")
    for lo, hi, v in rows:
        w(f"    (0x{lo:X}, 0x{hi:X}, {v}),\n")
    w("];\n\n")


def gcb_full(cp):
    v = gcb(cp)
    if in_ranges(cp, EXT_PICT_RANGES):
        v |= EXT_PICT
    return v


sys.stdout.write(f"""//! Unicode tables for grapheme clusters and `Character` properties.
//! Generated by `scripts/gen_unicode.py` from Unicode {u.unidata_version}; do not edit.

""")
# ASCII is handled in code, except for CR, LF and controls, so start at 0.
emit("GRAPHEME_BREAK", "Grapheme_Cluster_Break (low 7 bits) and Extended_Pictographic (0x80), by range.",
     table(gcb_full, 0))
emit("CHAR_PROPS", "Letter 1, Number 2, Uppercase 4, Lowercase 8, Punctuation 16, by range (non-ASCII).",
     table(props, 0x80))
