#!/usr/bin/env python3
"""Writes the tables in src/sema/normal_forms.swift from Python's unicodedata
module, which must be of the same version of Unicode as src/unicode_tables.rs.
"""
import pathlib
import unicodedata

PATH = pathlib.Path(__file__).resolve().parent.parent / "src/sema/normal_forms.swift"


def decompositions():
    for c in range(0xC0, 0x110000):
        d = unicodedata.decomposition(chr(c)) if not 0xAC00 <= c < 0xE000 else ""
        if not d or d[0] == "<":
            continue
        parts = [int(x, 16) for x in d.split()] + [0]
        kept = len(parts) == 3 and unicodedata.normalize("NFC", chr(c)) == chr(c)
        yield c | parts[0] << 21 | parts[1] << 42 | kept << 63


def marks():
    runs = []
    for c in range(0x300, 0x1F000):
        kind = (unicodedata.combining(chr(c)), unicodedata.category(chr(c)) == "Mn")
        if runs and runs[-1][1] == c - 1 and runs[-1][2] == kind:
            runs[-1][1] = c
        elif any(kind):
            runs.append([c, c, kind])
    return [a | b << 21 | kind[0] << 42 | kind[1] << 50 for a, b, kind in runs]


def table(words):
    words = [f"0x{w:X}" for w in words]
    return "".join("        " + ", ".join(words[i : i + 5]) + ",\n" for i in range(0, len(words), 5))


text = PATH.read_text()
rest = text[text.index("struct __NormalForms") :]
PATH.write_text(
    f"""// Foundation's normal forms of texts (UAX #15) and `folding`. The tables are
// from scripts/gen_normal_forms.py (Unicode {unicodedata.unidata_version}).
func __tsDecompositions() -> [UInt64] {{
    // The scalar, then the one or two that it stands for from bits 21 and 42,
    // and at the top whether it is also what they become.
    return [
{table(decompositions())}    ]
}}
func __tsMarks() -> [UInt64] {{
    // The first and the last scalar (from bit 21) of a class (from bit 42),
    // and at bit 50 whether they are marks without a width.
    return [
{table(marks())}    ]
}}
{rest}"""
)
