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
const JSON_OBJECTS: &str = "jsonObjects";
const DATE_FORMATS: &str = "dateFormats";
const NS_STRINGS: &str = "nsStrings";
const NS_REGEX: &str = "nsRegex";
const MODULES: &str = "moduleFunctions";
const DURATIONS: &str = "durations";
const DURATION_LOCALES: &str = "durationLocales";
const SCALARS: &str = "scalarProperties";
const WASM_MATH: &str = "wasmMath";
const MORE_MATH: &str = "moreMath";
const FLOAT_MATH: &str = "floatMath";
const MORE_FLOAT_MATH: &str = "moreFloatMath";
const NORMAL_FORMS: &str = "normalForms";
const NO_NORMAL_FORMS: &str = "noNormalForms";
const NO_PATTERNS: &str = "noPatterns";
/// What programs that need them name.
const NORMAL_FORM_NAMES: [&str; 8] = [
    "decomposedStringWithCanonicalMapping",
    "precomposedStringWithCanonicalMapping",
    "folding",
    "diacriticInsensitive",
    "localizedStandardContains",
    "localizedStandardRange",
    "localizedStandardCompare",
    "localizedCompare",
];
const PATTERN_SEARCHES: &str = "patterns";
/// The option of searches in strings that needs regular expressions.
const PATTERNS: &str = "regularExpression";
const ERRORS: &str = "foundationErrors";

/// C's functions on numbers that are always there. (A program that declares
/// some of them itself still gets the others.)
const MATH: [&str; 16] = [
    "floor", "ceil", "round", "trunc", "sqrt", "exp", "log", "log2", "log10", "sin", "cos", "tan", "pow", "atan2",
    "hypot", "fmod",
];

/// Those in `more_math.swift`.
const MORE_MATH_NAMES: [&str; 40] = [
    "asin",
    "acos",
    "atan",
    "sinh",
    "cosh",
    "tanh",
    "asinh",
    "acosh",
    "atanh",
    "exp2",
    "expm1",
    "log1p",
    "cbrt",
    "fabs",
    "rint",
    "nearbyint",
    "fmin",
    "fmax",
    "fdim",
    "copysign",
    "remainder",
    "scalbn",
    "ldexp",
    "logb",
    "ilogb",
    "modf",
    "frexp",
    "M_E",
    "M_LOG2E",
    "M_LOG10E",
    "M_LN2",
    "M_LN10",
    "M_PI",
    "M_PI_2",
    "M_PI_4",
    "M_1_PI",
    "M_2_PI",
    "M_2_SQRTPI",
    "M_SQRT2",
    "M_SQRT1_2",
];

/// What programs that ask for the properties of a scalar name.
const SCALAR_NAMES: [&str; 3] = ["unicodeScalars", "Unicode", "UnicodeScalar"];

/// What programs that format a `Duration` name.
const DURATION_NAMES: [&str; 6] =
    ["Duration", "ContinuousClock", "SuspendingClock", "measure", "minuteSecond", "hourMinuteSecond"];

pub(super) const ALL: [Extra; 29] = [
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
    Extra {
        section: JSON_OBJECTS,
        source: include_str!("json_objects.swift"),
        foundation: true,
        names: &["JSONSerialization", "NSNull"],
    },
    Extra {
        section: MODULES,
        source: include_str!("module_functions.swift"),
        foundation: false,
        names: &crate::module_names::SWIFT,
    },
    Extra {
        section: "foundationFunctions",
        source: include_str!("foundation_functions.swift"),
        foundation: true,
        names: &crate::module_names::FOUNDATION,
    },
    Extra {
        section: NS_STRINGS,
        source: include_str!("ns_strings.swift"),
        foundation: true,
        names: &["NSString", "NSRange", "NSNotFound", "NSMakeRange", "NSMaxRange"],
    },
    Extra {
        section: NS_REGEX,
        source: include_str!("ns_regex.swift"),
        foundation: true,
        names: &["NSRegularExpression", "NSTextCheckingResult"],
    },
    Extra {
        section: DATE_FORMATS,
        source: include_str!("date_formats.swift"),
        foundation: true,
        names: &["formatted"],
    },
    Extra {
        section: SCALARS,
        source: include_str!("scalar_properties.swift"),
        foundation: false,
        names: &["properties"],
    },
    Extra { section: WASM_MATH, source: include_str!("wasm_math.swift"), foundation: true, names: &[] },
    Extra { section: MORE_MATH, source: include_str!("more_math.swift"), foundation: true, names: &[] },
    Extra { section: FLOAT_MATH, source: include_str!("float_math.swift"), foundation: true, names: &[] },
    Extra { section: MORE_FLOAT_MATH, source: include_str!("more_float_math.swift"), foundation: true, names: &[] },
    Extra { section: NORMAL_FORMS, source: include_str!("normal_forms.swift"), foundation: true, names: &[] },
    Extra { section: NO_NORMAL_FORMS, source: include_str!("no_normal_forms.swift"), foundation: true, names: &[] },
    Extra { section: PATTERN_SEARCHES, source: include_str!("patterns.swift"), foundation: true, names: &[] },
    Extra {
        section: "simd",
        source: include_str!("simd.swift"),
        foundation: false,
        names: &["SIMD", "SIMD2", "SIMD3", "SIMD4", "SIMD8", "SIMD16", "SIMD32", "SIMD64", "SIMDMask", "SIMDScalar"],
    },
    Extra { section: "scanner", source: include_str!("scanner.swift"), foundation: true, names: &["Scanner"] },
    Extra { section: NO_PATTERNS, source: include_str!("no_patterns.swift"), foundation: true, names: &[] },
    Extra {
        section: "dateIntervals",
        source: include_str!("date_intervals.swift"),
        foundation: true,
        names: &["DateInterval"],
    },
    Extra { section: DURATIONS, source: include_str!("durations.swift"), foundation: true, names: &["formatted"] },
    Extra {
        section: DURATION_LOCALES,
        source: include_str!("duration_locales.swift"),
        foundation: true,
        names: &["formatted"],
    },
    Extra {
        section: ERRORS,
        source: include_str!("ns_errors.swift"),
        foundation: true,
        names: &[
            "NSError",
            "CustomNSError",
            "CocoaError",
            "NSLocalizedDescriptionKey",
            "NSLocalizedFailureReasonErrorKey",
            "NSLocalizedRecoverySuggestionErrorKey",
            "NSUnderlyingErrorKey",
            "NSCocoaErrorDomain",
            "NSPOSIXErrorDomain",
            "NSURLErrorDomain",
        ],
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
        NS_STRINGS => names(tokens, x.names, false) || names(tokens, &["NSRegularExpression", PATTERNS], false),
        NS_REGEX => names(tokens, x.names, false) || names(tokens, &[PATTERNS], false),
        PATTERN_SEARCHES => names(tokens, &[PATTERNS], false),
        NO_PATTERNS => !names(tokens, &[PATTERNS], false),
        NORMAL_FORMS => names(tokens, &NORMAL_FORM_NAMES, false),
        NO_NORMAL_FORMS => !names(tokens, &NORMAL_FORM_NAMES, false),
        DATE_FORMATS => names(tokens, x.names, true) && names(tokens, &["Date"], false),
        DURATIONS | DURATION_LOCALES => {
            let located = x.section == DURATIONS || names(tokens, &["Locale"], false);
            located && names(tokens, x.names, true) && names(tokens, &DURATION_NAMES, false)
        }
        WASM_MATH => {
            let of_module = names(tokens, &crate::module_names::FOUNDATION, false);
            of_module || names(tokens, &MATH[5..], false) || names(tokens, &MORE_MATH_NAMES, false)
        }
        MORE_MATH => names(tokens, &MORE_MATH_NAMES, false),
        FLOAT_MATH => names(tokens, &["Float"], false) && names(tokens, &MATH, false),
        MORE_FLOAT_MATH => names(tokens, &["Float"], false) && names(tokens, &MORE_MATH_NAMES, false),
        SCALARS => names(tokens, x.names, true) && names(tokens, &SCALAR_NAMES, false),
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
