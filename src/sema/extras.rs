//! Parts of the library that few programs need, each in a file of its own:
//! `units.swift`, `index_sets.swift`, `notifications.swift`,
//! `byte_counts.swift` and `searching.swift`. A program that names one of an
//! `Extra`'s `names` gets it, unless it declares one of them itself.

use crate::lexer::{StrPart, Tok, Token};

pub(super) struct Extra {
    /// What the self-hosted compiler calls it.
    pub(super) section: &'static str,
    pub(super) source: &'static str,
    /// Whether it is Foundation's.
    foundation: bool,
    names: &'static [&'static str],
}

const INDEX_SETS: &str = "indexSets";
const NOTIFICATIONS: &str = "notifications";
const BYTE_COUNTS: &str = "byteCounts";
const SEARCHING: &str = "searching";

const FILES: &str = "files";
const PROCESSES: &str = "processes";

pub(super) const ALL: [Extra; 8] = [
    Extra {
        section: "units",
        source: include_str!("units.swift"),
        foundation: true,
        names: &[
            "UnitConverterLinear",
            "UnitLength",
            "UnitMass",
            "UnitDuration",
            "UnitSpeed",
            "UnitArea",
            "UnitAngle",
            "UnitEnergy",
            "UnitPower",
            "UnitPressure",
            "UnitFrequency",
            "UnitVolume",
            "UnitTemperature",
            "UnitInformationStorage",
            "UnitFuelEfficiency",
            "UnitConverter",
            "Dimension",
            "Measurement",
        ],
    },
    Extra { section: INDEX_SETS, source: include_str!("index_sets.swift"), foundation: true, names: &["IndexSet"] },
    Extra {
        section: NOTIFICATIONS,
        source: include_str!("notifications.swift"),
        foundation: true,
        names: &["Notification", "NotificationCenter"],
    },
    Extra {
        section: BYTE_COUNTS,
        source: include_str!("byte_counts.swift"),
        foundation: true,
        names: &["ByteCountFormatter"],
    },
    Extra {
        section: SEARCHING,
        source: include_str!("searching.swift"),
        foundation: false,
        names: &["firstRange", "ranges", "trimmingPrefix", "trimPrefix", "replacing", "replace"],
    },
    Extra { section: FILES, source: include_str!("files.swift"), foundation: true, names: &FILE_NAMES },
    Extra {
        section: "streams",
        source: include_str!("streams.swift"),
        foundation: true,
        names: &["stdout", "stderr", "fputs", "puts", "fflush"],
    },
    Extra {
        section: PROCESSES,
        source: include_str!("processes.swift"),
        foundation: true,
        names: &["Process", "Pipe"],
    },
];

const FILE_NAMES: [&str; 5] = ["FileManager", "FileHandle", "FileAttributeKey", "FileAttributeType", "ObjCBool"];

/// The sections that `tokens` need.
pub(crate) fn uses(tokens: &[Token]) -> Vec<&'static str> {
    // (Many programs have a `Process` of their own.)
    let processes = names(tokens, &["executableURL", "Pipe"], false);
    let needed = |x: &&Extra| match x.section {
        SEARCHING => names(tokens, x.names, true) || searches(tokens),
        PROCESSES => processes,
        FILES => processes || names(tokens, x.names, false),
        _ => names(tokens, x.names, false),
    };
    ALL.iter().filter(needed).map(|x| x.section).collect()
}

/// Whether one of the names `all` is in `tokens`, if `members`, after a `.`.
fn names(tokens: &[Token], all: &[&str], members: bool) -> bool {
    tokens.iter().enumerate().any(|(i, t)| match &t.tok {
        Tok::Ident(n) => all.contains(&n.as_str()) && (!members || i > 0 && tokens[i - 1].tok == Tok::Dot),
        Tok::Str(parts) => parts.iter().any(|p| matches!(p, StrPart::Interp(inner) if names(inner, all, members))),
        _ => false,
    })
}

/// Whether `tokens` have a `split(separator:)` that is for more than one
/// element, as far as they tell, or a `contains([...])`.
fn searches(tokens: &[Token]) -> bool {
    let is = |t: &Token, name: &str| matches!(&t.tok, Tok::Ident(n) if n == name);
    tokens.windows(5).any(|w| {
        let single = match &w[4].tok {
            Tok::Str(parts) => matches!(parts.as_slice(), [StrPart::Lit(s)] if crate::unicode::graphemes(s).len() == 1),
            Tok::Int(_) => true,
            _ => false,
        };
        is(&w[0], "split") && w[1].tok == Tok::LParen && is(&w[2], "separator") && !single
            || w[0].tok == Tok::Dot && is(&w[1], "contains") && w[2].tok == Tok::LParen && w[3].tok == Tok::LBracket
    }) || tokens.iter().any(
        |t| matches!(&t.tok, Tok::Str(parts) if parts.iter().any(|p| matches!(p, StrPart::Interp(i) if searches(i)))),
    )
}

/// Whether one of the sections `used` needs `Collection`, `OperationQueue`
/// and `AnyHashable`, and `NumberFormatter`.
pub(crate) fn needs(used: &[&str]) -> (bool, bool, bool) {
    let sets = used.contains(&INDEX_SETS) || used.contains(&SEARCHING);
    (sets, used.contains(&NOTIFICATIONS), used.contains(&BYTE_COUNTS))
}

/// The sources that a program that needs the sections `used` and declares
/// `own` gets.
pub(super) fn sources(
    used: &[&str],
    foundation: bool,
    own: &std::collections::HashSet<String>,
) -> impl Iterator<Item = &'static str> {
    let free = |x: &&Extra| !x.names.iter().any(|n| own.contains(*n)) && (foundation || !x.foundation);
    let all: Vec<_> = ALL.iter().filter(|x| used.contains(&x.section)).filter(free).map(|x| x.source).collect();
    all.into_iter()
}

/// Whether a program gets `files.swift`.
pub(super) fn has_files(used: &[&str], own: &std::collections::HashSet<String>) -> bool {
    used.contains(&FILES) && !FILE_NAMES.iter().any(|n| own.contains(*n))
}
