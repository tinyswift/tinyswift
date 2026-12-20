//! The part of the standard library written in Swift: command-line
//! arguments and standard input, and with `import Foundation`, files. It
//! reaches the process through builtins (`__tsArgCount`, `__tsArg`,
//! `__tsReadLine`, `__tsReadFile`, ...) that every backend implements. A
//! program's own declaration of one of these names wins.

use crate::ast::{Arg, CallTarget, Callee, Expr, ExprKind, Item, Program};
use crate::diag::{Diagnostic, Result};

const PRELUDE: &str = r#"enum CommandLine {
    static var arguments: [String] {
        var args: [String] = []
        for i in 0..<__tsArgCount() {
            args.append(__tsArg(i))
        }
        return args
    }
}
func readLine(strippingNewline: Bool = true) -> String? {
    return __tsReadLine(strippingNewline)
}
struct Duration: Comparable, CustomStringConvertible {
    let _nanoseconds: Int
    static var zero: Duration {
        return Duration(_nanoseconds: 0)
    }
    static func seconds(_ seconds: Int) -> Duration {
        return Duration(_nanoseconds: seconds * 1_000_000_000)
    }
    static func milliseconds(_ milliseconds: Int) -> Duration {
        return Duration(_nanoseconds: milliseconds * 1_000_000)
    }
    static func microseconds(_ microseconds: Int) -> Duration {
        return Duration(_nanoseconds: microseconds * 1_000)
    }
    static func nanoseconds(_ nanoseconds: Int) -> Duration {
        return Duration(_nanoseconds: nanoseconds)
    }
    static func + (a: Duration, b: Duration) -> Duration {
        return Duration(_nanoseconds: a._nanoseconds + b._nanoseconds)
    }
    static func - (a: Duration, b: Duration) -> Duration {
        return Duration(_nanoseconds: a._nanoseconds - b._nanoseconds)
    }
    static func * (a: Duration, b: Int) -> Duration {
        return Duration(_nanoseconds: a._nanoseconds * b)
    }
    static func / (a: Duration, b: Int) -> Duration {
        return Duration(_nanoseconds: a._nanoseconds / b)
    }
    static func == (a: Duration, b: Duration) -> Bool {
        return a._nanoseconds == b._nanoseconds
    }
    static func < (a: Duration, b: Duration) -> Bool {
        return a._nanoseconds < b._nanoseconds
    }
    var description: String {
        return "\(Double(_nanoseconds) / 1_000_000_000) seconds"
    }
}
struct ContinuousClock {
    struct Instant: Comparable {
        let _nanoseconds: Int
        func duration(to other: ContinuousClock.Instant) -> Duration {
            return Duration(_nanoseconds: other._nanoseconds - _nanoseconds)
        }
        func advanced(by duration: Duration) -> ContinuousClock.Instant {
            return ContinuousClock.Instant(_nanoseconds: _nanoseconds + duration._nanoseconds)
        }
        static func - (a: ContinuousClock.Instant, b: ContinuousClock.Instant) -> Duration {
            return Duration(_nanoseconds: a._nanoseconds - b._nanoseconds)
        }
        static func + (a: ContinuousClock.Instant, b: Duration) -> ContinuousClock.Instant {
            return ContinuousClock.Instant(_nanoseconds: a._nanoseconds + b._nanoseconds)
        }
        static func == (a: ContinuousClock.Instant, b: ContinuousClock.Instant) -> Bool {
            return a._nanoseconds == b._nanoseconds
        }
        static func < (a: ContinuousClock.Instant, b: ContinuousClock.Instant) -> Bool {
            return a._nanoseconds < b._nanoseconds
        }
    }
    init() {}
    var now: ContinuousClock.Instant {
        return ContinuousClock.Instant(_nanoseconds: __tsMonotonicNanos())
    }
    func measure(_ work: () -> Void) -> Duration {
        let start = now
        work()
        return now - start
    }
}
"#;

/// The part of Foundation tinyswift provides.
const FOUNDATION: &str = r#"struct __FoundationError: Error {
    let path: String
}
func __tsContentsOfFile(_ path: String) throws -> String {
    guard let s = __tsReadFile(path) else {
        throw __FoundationError(path: path)
    }
    return s
}
func __tsWriteString(_ s: String, _ path: String) throws {
    if !__tsWriteFile(path, s) {
        throw __FoundationError(path: path)
    }
}
class FileManager {
    static let `default` = FileManager()
    func fileExists(atPath path: String) -> Bool {
        return __tsFileExists(path)
    }
    func removeItem(atPath path: String) throws {
        if !__tsRemoveFile(path) {
            throw __FoundationError(path: path)
        }
    }
}
struct Date: Comparable, CustomStringConvertible {
    let timeIntervalSince1970: Double
    init() {
        timeIntervalSince1970 = Double(__tsWallNanos()) / 1_000_000_000
    }
    init(timeIntervalSince1970: Double) {
        self.timeIntervalSince1970 = timeIntervalSince1970
    }
    init(timeIntervalSinceNow: Double) {
        timeIntervalSince1970 = Double(__tsWallNanos()) / 1_000_000_000 + timeIntervalSinceNow
    }
    var timeIntervalSinceNow: Double {
        return timeIntervalSince(Date())
    }
    func timeIntervalSince(_ date: Date) -> Double {
        return timeIntervalSince1970 - date.timeIntervalSince1970
    }
    func addingTimeInterval(_ interval: Double) -> Date {
        return Date(timeIntervalSince1970: timeIntervalSince1970 + interval)
    }
    static func == (a: Date, b: Date) -> Bool {
        return a.timeIntervalSince1970 == b.timeIntervalSince1970
    }
    static func < (a: Date, b: Date) -> Bool {
        return a.timeIntervalSince1970 < b.timeIntervalSince1970
    }
    var description: String {
        var seconds = Int(timeIntervalSince1970)
        if Double(seconds) > timeIntervalSince1970 {
            seconds -= 1
        }
        var days = seconds / 86400
        var rest = seconds % 86400
        if rest < 0 {
            days -= 1
            rest += 86400
        }
        // Days to a civil date (Howard Hinnant's algorithm).
        let z = days + 719468
        let era = (z >= 0 ? z : z - 146096) / 146097
        let doe = z - era * 146097
        let yoe = (doe - doe / 1460 + doe / 36524 - doe / 146096) / 365
        let doy = doe - (365 * yoe + yoe / 4 - yoe / 100)
        let mp = (5 * doy + 2) / 153
        let day = doy - (153 * mp + 2) / 5 + 1
        let month = mp < 10 ? mp + 3 : mp - 9
        let year = yoe + era * 400 + (month <= 2 ? 1 : 0)
        let date = "\(year)-\(__tsTwoDigits(month))-\(__tsTwoDigits(day))"
        let time = "\(__tsTwoDigits(rest / 3600)):\(__tsTwoDigits(rest / 60 % 60)):\(__tsTwoDigits(rest % 60))"
        return date + " " + time + " +0000"
    }
}
func __tsTwoDigits(_ n: Int) -> String {
    return n < 10 ? "0\(n)" : "\(n)"
}
"#;

fn item_name(item: &Item) -> Option<&str> {
    match item {
        Item::Struct(s) => Some(&s.name),
        Item::Enum(e) => Some(&e.name),
        Item::Func(f) => Some(&f.name),
        _ => None,
    }
}

/// Where the library's source positions start, past any program's, so
/// that its declarations can be told apart (see [`is_library`]).
const LIBRARY_BASE: usize = usize::MAX / 2;

/// Whether a declaration at `span` is part of the library.
pub fn is_library(span: crate::diag::Span) -> bool {
    span.start >= LIBRARY_BASE
}

/// Appends the standard library's declarations the program does not
/// declare itself (and Foundation's, when it imports Foundation).
pub(super) fn add_prelude(program: &mut Program, foundation: bool) {
    let own: std::collections::HashSet<String> =
        program.items.iter().filter_map(item_name).map(str::to_string).collect();
    let sources: &[&str] = if foundation { &[PRELUDE, FOUNDATION] } else { &[PRELUDE] };
    for src in sources {
        let mut tokens = crate::lexer::lex(src).expect("the standard library lexes");
        for t in &mut tokens {
            t.span.start += LIBRARY_BASE;
            t.span.end += LIBRARY_BASE;
        }
        let lib = crate::parser::parse(tokens).expect("the standard library parses");
        program.items.extend(
            lib.items
                .into_iter()
                .filter(|i| item_name(i).is_none_or(|n| !own.contains(n.split('.').next().unwrap_or(n)))),
        );
    }
}

/// Foundation's `String(contentsOfFile:encoding:)` and
/// `write(toFile:atomically:encoding:)` become calls of the library's
/// functions.
pub(super) fn foundation_call(e: &mut Expr) -> Result<()> {
    let ExprKind::Call { callee, args, target } = &mut e.kind else { return Ok(()) };
    let labels: Vec<Option<&str>> = args.iter().map(|a| a.label.as_deref()).collect();
    let (func, span, recv) = match callee {
        Callee::Name(n, span) if n == "String" && labels == [Some("contentsOfFile"), Some("encoding")] => {
            ("__tsContentsOfFile", *span, None)
        }
        Callee::Method(recv, n, span)
            if n == "write" && labels == [Some("toFile"), Some("atomically"), Some("encoding")] =>
        {
            let r = std::mem::replace(&mut **recv, Expr::new(ExprKind::Nil, *span));
            ("__tsWriteString", *span, Some(r))
        }
        _ => return Ok(()),
    };
    let encoding = args.pop().unwrap();
    let utf8 = matches!(&encoding.value.kind, ExprKind::ImplicitMember(m, _) if m == "utf8")
        || matches!(&encoding.value.kind, ExprKind::Member(_, m, _) if m == "utf8");
    if !utf8 {
        return Err(Diagnostic::error(encoding.value.span, "only the '.utf8' encoding is supported"));
    }
    if recv.is_some() {
        // `atomically:` changes nothing here.
        args.pop();
    }
    let mut new_args: Vec<Arg> = recv.into_iter().map(|r| Arg { label: None, value: r }).collect();
    for mut a in args.drain(..) {
        a.label = None;
        new_args.push(a);
    }
    *args = new_args;
    *callee = Callee::Name(func.to_string(), span);
    *target = CallTarget::Unresolved;
    Ok(())
}
