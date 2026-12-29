// Errors in the program being compiled, and how they are shown: as text for
// people and as JSON for editors and agents, as src/diag.rs does.

// A suggested edit: replaces what is between `at` and `end`, which must be
// `old`, with `text`.
struct FixIt {
    let title: String
    let at: Int
    let end: Int
    let old: String
    let text: String
}

// A mistake in the program, and where it is in the sources.
struct Diagnostic: Error {
    let message: String
    let at: Int
    // Where the text at fault ends; `noPlace` for the end of the token at
    // `at`.
    var end = noPlace
    var notes: [String] = []
    var fixes: [FixIt] = []

    init(_ message: String, at: Int, end: Int = noPlace, notes: [String] = [], fixes: [FixIt] = []) {
        self.message = plainMessage(message)
        // What is nowhere in the sources is shown at their start.
        self.at = max(at, 0)
        self.end = at < 0 ? 0 : end
        self.notes = notes.map { plainMessage($0) }
        self.fixes = fixes.map {
            FixIt(title: plain($0.title), at: $0.at, end: $0.end, old: plain($0.old), text: plain($0.text))
        }
    }
}

// The files of a program, one after the other. Positions are indices into
// `chars`.
final class Sources {
    var names: [String] = []
    var chars: [Character] = []
    var starts: [Int] = []
    // Their modules, if they are known.
    var files: SourceFiles? = nil

    init() {}

    func add(_ name: String, _ text: String) {
        add(name, characters: sourceCharacters(text))
    }

    func add(_ name: String, characters: [Character]) {
        // A line break after each file, so that the end of one is not the
        // start of the next.
        if !names.isEmpty {
            chars.append("\n")
        }
        names.append(name)
        starts.append(chars.count)
        chars += characters
    }

    func clear() {
        names = []
        chars = []
        starts = []
    }

    func fileOf(_ at: Int) -> Int {
        var file = 0
        for k in 0..<starts.count where starts[k] <= at {
            file = k
        }
        return file
    }

    // The line and column of `at` in its file, counted from 1.
    func lineColumnOf(_ at: Int) -> (Int, Int) {
        return lineColumn(chars, starts[fileOf(at)], at)
    }

    // Where the token that starts at `at` ends.
    func tokenEnd(_ at: Int) -> Int {
        if at >= chars.count {
            return chars.count
        }
        if chars[at] == "\n" {
            // The end of a file.
            return at
        }
        if let end = files?.joinedEnds[at] {
            return end
        }
        var end = at
        if isDigit(chars[at]) && at > 0 && chars[at - 1] == "." && !(at > 1 && chars[at - 2] == ".") {
            // `t.0.1`: a tuple's index.
            while end < chars.count && isDigit(chars[end]) {
                end += 1
            }
            return end
        }
        var lexer = Lexer(src: chars, end: chars.count, pos: at, inner: true, operators: DeclaredOperators(chars))
        _ = try? lexer.next(at)
        return lexer.pos
    }

    func end(_ d: Diagnostic) -> Int {
        return d.end >= 0 ? d.end : tokenEnd(d.at)
    }

    // The fixes of `d` that apply to these sources.
    func fixes(_ d: Diagnostic) -> [FixIt] {
        let placed = d.fixes.map { f in
            f.end == noPlace && f.at >= 0 ? FixIt(title: f.title, at: f.at, end: tokenEnd(f.at), old: f.old, text: f.text) : f
        }
        return placed.filter { f in
            f.at >= 0 && f.at <= f.end && f.end <= chars.count
                && (f.old.isEmpty || String(chars[f.at..<f.end]) == f.old)
        }
    }

    // `d` with its place, the line it is about, its notes and fixes.
    func render(_ d: Diagnostic) -> String {
        let (line, column) = lineColumnOf(d.at)
        let (endLine, endColumn) = lineColumnOf(end(d))
        func isEnd(_ i: Int) -> Bool {
            return i >= chars.count || chars[i] == "\n"
        }
        var from = d.at
        while from > 0 && !isEnd(from - 1) {
            from -= 1
        }
        var to = d.at
        while !isEnd(to) {
            to += 1
        }
        while to > from && chars[to - 1] == "\r" {
            to -= 1
        }
        let width = endLine == line && endColumn > column ? endColumn - column : 1
        let number = String(line)
        let space = String(repeating: " ", count: number.count)
        var out = [
            "\(names[fileOf(d.at)]):\(line):\(column): error: \(d.message)",
            "\(space) |",
            "\(number) | \(String(chars[from..<to]))",
            "\(space) | \(String(repeating: " ", count: column - 1))\(String(repeating: "^", count: width))",
        ]
        out += d.notes.map { "\(space) = note: \($0)" }
        for f in fixes(d) {
            let (line, column) = lineColumnOf(f.at)
            out.append("\(space) = fix-it: \(f.title) (at \(line):\(column))")
        }
        return out.joined(separator: "\n")
    }

    // `d` as a JSON object on one line.
    func renderJSON(_ d: Diagnostic) -> String {
        let notes = d.notes.map { jsonString($0) }
        let edits = fixes(d).map {
            "{\"title\":\(jsonString($0.title)),\(placeJSON($0.at, $0.end)),\"text\":\(jsonString($0.text))}"
        }
        return "{\"severity\":\"error\",\(placeJSON(d.at, end(d))),\"message\":\(jsonString(d.message)),"
            + "\"notes\":[\(notes.joined(separator: ","))],\"fixes\":[\(edits.joined(separator: ","))]}"
    }

    func placeJSON(_ at: Int, _ end: Int) -> String {
        let (line, column) = lineColumnOf(at)
        let (endLine, endColumn) = lineColumnOf(end)
        return "\"file\":\(jsonString(names[fileOf(at)])),\"line\":\(line),\"column\":\(column),"
            + "\"endLine\":\(endLine),\"endColumn\":\(endColumn)"
    }
}

// `s` as a JSON string, in which "\r" is `carriageReturn`: src/diag.rs and
// src/json.rs write it differently.
func jsonString(_ s: String, carriageReturn: String = "\\u000d") -> String {
    var out = "\""
    for u in s.unicodeScalars {
        switch u.value {
        case 34:
            out += "\\\""
        case 92:
            out += "\\\\"
        case 10:
            out += "\\n"
        case 9:
            out += "\\t"
        case 13:
            out += carriageReturn
        case 0..<32:
            let digits = String(Int(u.value), radix: 16)
            out += "\\u" + String(repeating: "0", count: 4 - digits.count) + digits
        default:
            out.append(Character(u))
        }
    }
    return out + "\""
}

// What the front end's error `e` says, if it is about the program: other
// errors are about what the front end does not support yet.
func diagnostic(_ e: Error) -> Diagnostic? {
    if let e = e as? LexError {
        return Diagnostic(e.message, at: e.at, end: e.end, notes: e.notes)
    }
    if let e = e as? ParseError {
        // "unsupported: ..." marks what the ported parser lacks.
        return e.message.hasPrefix("unsupported:") ? nil : Diagnostic(e.message, at: e.at, end: e.end, notes: e.notes)
    }
    if let e = e as? CheckError {
        return Diagnostic(e.message, at: e.at, end: e.end, notes: e.notes, fixes: e.fixes)
    }
    return nil
}
