// swift-flags: -enable-bare-slash-regex
// RegexBuilder: regular expressions made of parts.
import RegexBuilder

let word = OneOrMore(.word)
let email = Regex {
    Capture {
        ZeroOrMore {
            word
            "."
        }
        word
    }
    "@"
    Capture {
        word
        OneOrMore {
            "."
            word
        }
    }
}
let text = "My email is my.name@example.com."
if let match = text.firstMatch(of: email) {
    let (whole, name, domain) = match.output
    print(whole, name, domain, separator: "|")
}

// What is captured as another type, and captures that may be missing.
enum Kind: String { case credit = "CREDIT", debit = "DEBIT" }
let line = Regex {
    TryCapture {
        ChoiceOf {
            "CREDIT"
            "DEBIT"
        }
    } transform: { Kind(rawValue: String($0)) }
    OneOrMore(.whitespace)
    Capture { Repeat(.digit, 1...2) } transform: { Int($0)! }
    "/"
    Capture(Repeat(.digit, count: 4))
    Optionally {
        OneOrMore(.whitespace)
        Capture(OneOrMore(.any, .reluctant))
        "!"
    }
    Anchor.endOfLine
}
for l in ["CREDIT  04/2025", "DEBIT 12/2024 rent!", "OTHER 1/2020"] {
    if let m = l.wholeMatch(of: line) {
        print(m.output.1, m.output.2 + 1, m.output.3, m.output.4 ?? "-")
    } else {
        print("no match")
    }
}

// Choices with captures.
let choice = Regex {
    ChoiceOf {
        Regex {
            "x"
            Capture(.digit)
        }
        Capture { "y" }
        "z"
    }
}
for m in "x1yz".matches(of: choice) {
    print(m.output.0, m.output.1 as Any, m.output.2 as Any)
}

// References.
let kind = Reference(Substring.self)
let amount = Reference(Int.self)
let named = Regex {
    Capture(as: kind) { word }
    ":"
    TryCapture(as: amount) {
        OneOrMore(.digit)
    } transform: { Int($0) }
    ";"
    kind
}
if let m = "a:1;b tea:42;tea".firstMatch(of: named) {
    print(m[kind], m[amount] + 1, m.output.0)
}

// Classes of characters.
let hex = Regex {
    "#"
    Capture {
        Repeat(CharacterClass("a"..."f", .digit), count: 6)
    }
}
print("color: #12abEF #12abef".firstMatch(of: hex)!.output.1)
print("color: #12abEF".firstMatch(of: hex.ignoresCase())!.output.1)
let vowels = CharacterClass.anyOf("aeiou")
print("strength in air".matches(of: OneOrMore(vowels.inverted)).map { String($0.output) })
print("a-b_c".replacing(CharacterClass(.word, .anyOf("-")).inverted, with: "?"))
print("héllo wörld".matches(of: One(.word.subtracting("a"..."z"))).count)

// Literals and more parts in one; what comes next.
let mixed = Regex {
    /(?<first>\w+)\s/
    Lookahead { "B" }
    Capture(/(\w)(\w+)/)
    NegativeLookahead("!")
}
let m = "say Ab Bcd".firstMatch(of: mixed)!
print(m.output.0, m.output.1, m.output.2, m.output.3, m.output.4)

// How often, and how much.
let quoted = Regex {
    "\""
    Capture { ZeroOrMore(.reluctant) { CharacterClass.any } }
    "\""
}
print("a \"b\" c \"d\"".matches(of: quoted).map { $0.output.1 })
let twos = Regex {
    Anchor.startOfSubject
    Repeat(2...) { "ab" }
    Local { Optionally("c") }
}
print("ababab".firstMatch(of: twos)!.output, "ab".firstMatch(of: twos) == nil, "ababc".wholeMatch(of: twos) != nil)

// Types that are a part.
struct Version: RegexComponent {
    var regex: Regex<(Substring, Int, Int)> {
        Regex {
            Capture { OneOrMore(.digit) } transform: { Int($0)! }
            "."
            Capture { OneOrMore(.digit) } transform: { Int($0)! }
        }
    }
}
let tool = Regex {
    Capture(OneOrMore(.word))
    " "
    Version()
}
if let m = "swift 6.2".firstMatch(of: tool) {
    print(m.output.1, m.output.2, m.output.3)
}
struct Failure: Error {}
let failing = Regex {
    Capture { OneOrMore(.digit) } transform: { text -> Int in
        guard text.count < 3 else { throw Failure() }
        return Int(text)!
    }
}
do {
    print(try failing.firstMatch(in: "12")!.output.1)
    print(try failing.firstMatch(in: "123")!.output.1)
} catch {
    print("failed")
}
