//! Types of the library that only the programs that name one get
//! (`more.swift`, `more_collections.swift`, `buffers.swift`): `AnyHashable`,
//! `KeyValuePairs`, `ContiguousArray`, `TextOutputStream`, which `print(to:)`
//! needs too, and buffer pointers.

use super::*;
use crate::lexer::{StrPart, Tok, Token};

const ANY_HASHABLE: &str = "AnyHashable";
const NAMES: [&str; 30] = [
    ANY_HASHABLE,
    "TextOutputStream",
    "MemoryLayout",
    "Identifiable",
    "LosslessStringConvertible",
    "ObjectIdentifier",
    "isKnownUniquelyReferenced",
    "AnyIterator",
    "AnySequence",
    "IteratorSequence",
    "UnfoldSequence",
    "UnfoldFirstSequence",
    "sequence",
    "numericCast",
    "withExtendedLifetime",
    "StringInterpolation",
    "DefaultStringInterpolation",
    "StringInterpolationProtocol",
    "RandomNumberGenerator",
    "SystemRandomNumberGenerator",
    "unsafeBitCast",
    "Unmanaged",
    "withoutActuallyEscaping",
    "_isDebugAssertConfiguration",
    "withCString",
    "utf16Offset",
    "@__Weakly",
    "@__Unownedly",
    "cString",
    "validatingCString",
];
const COLLECTION_TYPES: [&str; 7] = [
    "KeyValuePairs",
    "ContiguousArray",
    "CollectionOfOne",
    "Repeated",
    "repeatElement",
    "difference",
    "CollectionDifference",
];

/// Foundation's calendar, time zones and formatters of dates
/// (`dates.swift`).
pub(super) const DATE_NAMES: [&str; 5] = ["TimeZone", "Calendar", "DateComponents", "DateFormatter", "Locale"];

/// Foundation's decimal numbers and formatter of numbers (`decimals.swift`).
pub(super) const DECIMAL_NAMES: [&str; 5] =
    ["Decimal", "NSNumber", "NSDecimalNumber", "NumberFormatter", "NSDecimalRound"];

/// Foundation's URLs (`urls.swift`).
pub(super) const URL_NAMES: [&str; 3] = ["URL", "URLComponents", "URLQueryItem"];

/// Queues of jobs (`dispatch.swift`).
const DISPATCH_NAMES: [&str; 13] = [
    "DispatchQueue",
    "DispatchGroup",
    "DispatchSemaphore",
    "DispatchWorkItem",
    "DispatchWorkItemFlags",
    "DispatchTime",
    "DispatchWallTime",
    "DispatchTimeInterval",
    "DispatchTimeoutResult",
    "DispatchQoS",
    "DispatchPredicate",
    "dispatchMain",
    "dispatchPrecondition",
];

/// Foundation's threads and locks (`threads.swift`).
const THREAD_NAMES: [&str; 12] = [
    "Thread",
    "QualityOfService",
    "NSLocking",
    "NSRecursiveLock",
    "NSCondition",
    "RunLoop",
    "Operation",
    "BlockOperation",
    "OperationQueue",
    "detachNewThread",
    "sleep",
    "usleep",
];

/// What names a regular expression (`regex.swift`); its literals do, too.
pub(super) const REGEX_NAMES: [&str; 3] = ["Regex", "RegexComponent", "AnyRegexOutput"];

/// What shows the parts of values (`mirror.swift`).
/// What `key_paths.swift` and `comparators.swift` declare.
pub(crate) const KEY_PATH_NAMES: [&str; 7] = [
    "PartialKeyPath",
    "AnyKeyPath",
    "KeyPathComparator",
    "SortDescriptor",
    "SortComparator",
    "SortOrder",
    "ComparableComparator",
];

const MIRROR_NAMES: [&str; 3] = ["Mirror", "dump", "CustomReflectable"];

/// What gives or names a buffer pointer (`buffers.swift`).
const BUFFER_NAMES: [&str; 14] = [
    "unsafeUninitializedCapacity",
    "UnsafeBufferPointer",
    "UnsafeMutableBufferPointer",
    "UnsafeRawBufferPointer",
    "UnsafeMutableRawBufferPointer",
    "withUnsafeBufferPointer",
    "withUnsafeMutableBufferPointer",
    "withUnsafeBytes",
    "withUnsafeMutableBytes",
    "withUnsafeTemporaryAllocation",
    "withUTF8",
    "withUnsafePointer",
    "withUnsafeMutablePointer",
    "withContiguousStorageIfAvailable",
];

/// Whether `tokens` name one of the types, one of the collections, and
/// buffer pointers.
pub(crate) fn uses(tokens: &[Token]) -> (bool, bool, bool) {
    let named = |names: &[&str]| tokens.iter().any(|t| matches!(&t.tok, Tok::Ident(n) if names.contains(&n.as_str())));
    let prints = |w: &[Token]| {
        matches!(&w[0].tok, Tok::Ident(n) if n == "to")
            && w[1].tok == Tok::Colon
            && matches!(w[2].tok, Tok::Amp | Tok::Op(BinOp::BitAnd))
    };
    (
        named(&NAMES)
            || tokens.windows(2).any(is_lazy)
            || tokens.windows(3).any(prints)
            || tokens.iter().any(interpolates_more),
        named(&COLLECTION_TYPES),
        named(&BUFFER_NAMES),
    )
}

/// Whether `e` is `xs.lazy.map { ... }`, perhaps with more steps between.
pub(super) fn steps_lazily(e: &Expr) -> bool {
    let ExprKind::Call { callee: Callee::Method(base, name, _), .. } = &e.kind else { return false };
    let mut from = base;
    let mut lazily = matches!(name.as_str(), "map" | "filter" | "compactMap" | "flatMap");
    while lazily {
        from = match &from.kind {
            ExprKind::Member(_, n, _) if n == "lazy" => return true,
            ExprKind::Call { callee: Callee::Method(x, n, _), .. } => {
                lazily = matches!(
                    n.as_str(),
                    "map" | "filter" | "compactMap" | "flatMap" | "prefix" | "dropFirst" | "drop" | "reversed"
                );
                x
            }
            _ => return false,
        };
    }
    false
}

/// Whether `tokens` name Foundation's `Data`, which is a collection, or
/// make one.
pub(crate) fn uses_data(tokens: &[Token]) -> bool {
    let is = |t: &Token, name: &str| matches!(&t.tok, Tok::Ident(n) if n == name);
    let imports = |w: &[Token]| is(&w[1], "Foundation") && is(&w[0], "import");
    // `text.data(using: ...)`
    let makes = |w: &[Token]| is(&w[0], "data") && w[1].tok == Tok::LParen && is(&w[2], "using");
    let named = |t: &Token| is(t, "Data") || is(t, "JSONEncoder");
    tokens.windows(2).any(imports) && (tokens.iter().any(named) || tokens.windows(3).any(makes))
}

/// Whether `tokens` use the positions in a `Set`, as far as they tell.
pub(crate) fn uses_set_indexes(tokens: &[Token]) -> bool {
    let is = |t: &Token, name: &str| matches!(&t.tok, Tok::Ident(n) if n == name);
    let index = |t: &Token| ["startIndex", "endIndex", "firstIndex", "indices"].iter().any(|n| is(t, n));
    let removes = |w: &[Token]| is(&w[0], "remove") && is(&w[2], "at");
    tokens.iter().any(|t| is(t, "Set")) && (tokens.iter().any(index) || tokens.windows(3).any(removes))
}

/// Whether `tokens` name one of the types for dates, for decimal numbers, and
/// for URLs.
pub(crate) fn uses_formats(tokens: &[Token]) -> (bool, bool, bool) {
    let named = |names: &[&str]| tokens.iter().any(|t| matches!(&t.tok, Tok::Ident(n) if names.contains(&n.as_str())));
    let urls =
        named(&URL_NAMES) || named(&["temporaryDirectory", "homeDirectoryForCurrentUser", "executableURL", "Pipe"]);
    (named(&DATE_NAMES), named(&DECIMAL_NAMES), urls)
}

/// Whether `tokens` name something of Dispatch, and one of the threads and
/// locks of Foundation. (`Task.sleep` is something else.)
pub(crate) fn uses_queues(tokens: &[Token]) -> (bool, bool) {
    let named = |names: &[&str]| {
        tokens.iter().enumerate().any(|(i, t)| {
            matches!(&t.tok, Tok::Ident(n) if names.contains(&n.as_str())) && !(i > 0 && tokens[i - 1].tok == Tok::Dot)
        })
    };
    (named(&DISPATCH_NAMES), named(&THREAD_NAMES))
}

/// Whether `tokens` name what shows the parts of values, other than a `dump`
/// of the program.
pub(crate) fn uses_mirrors(tokens: &[Token]) -> bool {
    let named = |t: &Token, name: &str| matches!(&t.tok, Tok::Ident(n) if n == name);
    let own = tokens.windows(2).any(|w| w[0].tok == Tok::Func && named(&w[1], "dump"));
    MIRROR_NAMES.iter().any(|n| !(own && *n == "dump") && tokens.iter().any(|t| named(t, n)))
}

/// Whether `tokens` name something of `KEY_PATH_NAMES`.
pub(crate) fn uses_key_paths(tokens: &[Token]) -> bool {
    tokens.iter().any(|t| matches!(&t.tok, Tok::Ident(n) if KEY_PATH_NAMES.contains(&n.as_str())))
}

/// Whether `tokens` name a regular expression.
pub(crate) fn uses_regex(tokens: &[Token]) -> bool {
    tokens.iter().any(|t| match &t.tok {
        Tok::Ident(n) => REGEX_NAMES.contains(&n.as_str()),
        Tok::Str(parts) => parts.iter().any(|p| matches!(p, StrPart::Interp(inner) if uses_regex(inner))),
        _ => false,
    })
}

/// Whether `w` is `.lazy`.
fn is_lazy(w: &[Token]) -> bool {
    w[0].tok == Tok::Dot && matches!(&w[1].tok, Tok::Ident(n) if n == "lazy")
}

/// Whether `t` is a literal with `\(x, label: y)` in it.
fn interpolates_more(t: &Token) -> bool {
    let Tok::Str(parts) = &t.tok else { return false };
    parts.iter().any(|p| {
        let StrPart::Interp(inner) = p else { return false };
        let mut depth = 0;
        inner.get(1).is_some_and(|t| t.tok == Tok::Colon)
            || inner.iter().any(|t| {
                match t.tok {
                    Tok::LParen | Tok::LBracket | Tok::LBrace => depth += 1,
                    Tok::RParen | Tok::RBracket | Tok::RBrace => depth -= 1,
                    _ => {}
                }
                depth == 0 && t.tok == Tok::Comma || interpolates_more(t)
            })
    })
}

impl Checker {
    /// `print(a, b, to: &stream)` as a call of the library's `__tsPrintTo`.
    pub(super) fn print_to(&self, e: &mut Expr) {
        let span = e.span;
        let ExprKind::Call { callee: Callee::Name(n, at), args, .. } = &mut e.kind else { return };
        // `Swift.print` where the program has a `print` of its own.
        let named = n == "__tsSwift_print";
        if !named && (n != "print" || !self.generic_funcs.contains_key("__tsPrintTo") || self.declares("print")) {
            return;
        }
        let k = args.iter().position(|a| a.label.as_deref() == Some("to"));
        if k.is_none() && !named {
            return;
        }
        let stream = k.map(|k| args.remove(k).value);
        let mut items = Vec::new();
        let mut rest = Vec::new();
        for a in std::mem::take(args) {
            if a.label.is_some() {
                rest.push(a);
            } else {
                let at = a.value.span;
                items.push(Expr::new(ExprKind::Str(vec![InterpPart::Expr(a.value)]), at));
            }
        }
        *n = if stream.is_some() { "__tsPrintTo" } else { "__tsPrintTexts" }.into();
        let _ = at;
        args.extend(stream.map(|value| Arg { label: None, value }));
        args.push(Arg { label: None, value: Expr::new(ExprKind::ArrayLit(items), span) });
        args.extend(rest);
    }

    /// Whether the program has a function `name`.
    pub(super) fn declares(&self, name: &str) -> bool {
        self.funcs.keys().any(|k| k.0 == name) || self.generic_funcs.contains_key(name)
    }

    /// Whether `t` is the library's `AnyHashable`.
    pub(super) fn is_any_hashable(&self, t: Type) -> bool {
        matches!(t, Type::Struct(id) if self.struct_info(id).name == ANY_HASHABLE)
            && self.type_places.get(ANY_HASHABLE).is_some_and(|p| stdlib::is_library(*p))
    }

    /// `let h: AnyHashable = x`: turns `e` into `AnyHashable(x)`.
    pub(super) fn as_any_hashable(&mut self, e: &mut Expr, expected: Option<Type>) {
        let Some(t) = expected.map(|t| t.optional_inner().unwrap_or(t)) else { return };
        if !self.is_any_hashable(t) {
            return;
        }
        if matches!(e.kind, ExprKind::Nil | ExprKind::ImplicitMember(..)) {
            return;
        }
        let Ok(have) = self.expr(&mut e.clone(), None) else { return };
        if have == t || have.optional_inner() == Some(t) || !self.is_hashable(have) {
            return;
        }
        let span = e.span;
        let value = std::mem::replace(e, Expr::new(ExprKind::Nil, span));
        let args = vec![Arg { label: None, value }];
        e.kind =
            ExprKind::Call { callee: Callee::Name(ANY_HASHABLE.into(), span), args, target: CallTarget::Unresolved };
    }
}
