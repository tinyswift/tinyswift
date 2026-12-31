// swift-flags: -enable-bare-slash-regex
// Regular expressions: literals, what they match, and everything that takes one.
func all(_ r: Regex<Substring>, _ s: String) -> [String] { s.matches(of: r).map { String($0.output) } }
func takes<T>(_ r: Regex<T>, _ s: String) -> Bool { s.wholeMatch(of: r) != nil }
func ~= (r: Regex<Substring>, s: String) -> Bool { s.wholeMatch(of: r) != nil }
struct P { static let id = /[A-Z]{2}\d+/ }

func literals() throws {
    let text = "key = value; n=42"
    if let m = text.firstMatch(of: /(\w+)\s*=\s*(\w+)/) {
        print(m.0, m.1, m.2, text[m.range])
    }
    for m in text.matches(of: /(?<k>\w+)\s*=\s*(?<v>\w+)/) {
        print(m.k, m.v, m.output.k.count)
    }
    let t = "a = b"; if let m = t.firstMatch(of: /(\w)/) { print(m.0) }
}

func caseByCase() throws {
    func kind(_ s: String) -> String {
        switch s {
        case /\d+/: return "number"
        case /[a-z_]\w*/: return "name"
        case /"[^"]*"/: return "text"
        default: return "other"
        }
    }
    print(["12", "ab_1", "\"x y\"", "+"].map(kind))
}

func replacing() throws {
    var s = "The quick  brown fox"
    print(s.split(separator: /\s+/))
    print(s.replacing(/\b(\w)(\w*)\b/) { m in m.output.1.uppercased() + m.output.2 })
    s.replace(/quick/.ignoresCase(), with: "slow")
    print(s, s.contains(/BROWN/.ignoresCase()), s.contains(/BROWN/), s.starts(with: /The/))
    print(s.trimmingPrefix(/\w+\s/), s.ranges(of: /o/).count)
    print("a,b;c".split(separator: /[,;]/), "a--b".replacing("--", with: "+"))
}

func atRunTime() throws {
    let r = try Regex("(a+)(b)?")
    let m = "xaay".firstMatch(of: r)!
    print(m.output[0].substring ?? "-", m[1].substring ?? "-", m[2].substring == nil, m.output.count)
    do {
        _ = try Regex("(a")
    } catch {
        print("not a regex")
    }
    print("aab".wholeMatch(of: r) != nil)
    let q: Regex<AnyRegexOutput> = try Regex(#"\d{2,3}"#)
    print("1 12 1234".matches(of: q).map { "\($0.output[0].substring!)" })
}

func extended() throws {
    let r = #/
        (?<year> \d{4})  # the year
        [\-/]
        (?<month> \d{2})?
    /#
    print("on 2024/11".firstMatch(of: r)?.output.month ?? "none")
    print("on 2024-".firstMatch(of: r)?.output.month ?? "none")
    let path = #/usr/(local/)?bin/#
    print("/usr/local/bin".contains(path), "\("a1".firstMatch(of: /\d/)!.output)")
    print(takes(/a|b/, "b"), try /x(y)/.firstMatch(in: "axy")!.output.1)
    print("AB12".wholeMatch(of: P.id) != nil)
    let a = 10, b = 2
    print(a / b, a / b, [6, 3].reduce(36, /))
}

func rules() throws {
    print(all(/a+?/, "aaa"), all(/a{2}/, "aaaaa"), all(/a{2,}/, "aaaaa"), all(/a{1,2}?b/, "aab"))
    print(all(/[^\d\s]+/, "ab1 c2"), all(/[a-c&&[^b]]/, "abcabc"), all(/[\w--\d]/, "a1b2"))
    print(all(/(?:ab|a)c/, "abcac"), all(/\bthe\b/, "the then the"), all(/x*/, "axb"))
    print(all(/(?i)HeLLo/, "hello HELLO"), all(/(?i:a)b/, "Ab AB"), all(/a.c/, "abc a\nc"))
    print(all(/(?s)a.c/, "abc a\nc"), all(/(?m)^\w+$/, "ab\ncd\n"), all(/^\w+/, "ab\ncd"))
    print("aabb".firstMatch(of: /(\w)\1/)!.output, "xyyx".wholeMatch(of: /(?<a>x)(?<b>y)\k<b>\k<a>/) != nil)
    print("foobar foobaz".matches(of: /foo(?=baz)/).count, "foobar foobaz".matches(of: /foo(?!baz)/).count)
    print("aaab".firstMatch(of: /(?>a+)ab/) == nil, "aaab".firstMatch(of: /a++b/) != nil)
    print("(a)(b)".matches(of: /\((\w)\)/).map { $0.output.1 }.joined(separator: "+"))
    let list = "1,2,,3"
    print(list.split(separator: /,/), list.split(separator: /,/, omittingEmptySubsequences: false).count)
    print(list.split(separator: /,/, maxSplits: 1), list.replacing(/,+/, with: ";", maxReplacements: 2))
    let email = /([a-z0-9._%+\-]+)@([a-z0-9.\-]+\.[a-z]{2,})/.ignoresCase()
    let text = "Write to Ann.Lee@Example.com or bob@test.org."
    for m in text.matches(of: email) {
        let (whole, user, host) = m.output
        print(whole, user.lowercased(), host.count)
    }
    print("héllo wörld".matches(of: /\w+/).map { $0.output }, "e\u{301}a".firstMatch(of: /./)!.output.count)
    print("日本語 text".replacing(/\p{Letter}+/, with: "_"), "a\tb".replacing(/\t/, with: "\\t"))
    var csv = "a;b ;c"
    csv.replace(/\s*;\s*/) { _ in "," }
    print(csv, csv.firstRange(of: /b/).map { csv[$0] } ?? "-")
    if let m = "x=1".firstMatch(of: /(\w)=(\d)?(z)?/) {
        switch m.output {
        case (_, let k, let v?, nil): print(k, v)
        default: print("other")
        }
    }
    for line in "GET /a 200\nPOST /b 404\nbad".split(separator: "\n") {
        guard let m = line.wholeMatch(of: /(?<method>[A-Z]+) (?<path>\S+) (?<code>\d{3})/) else {
            print("no match:", line)
            continue
        }
        print(m.method, m.path, Int(m.code)! + 1, line[m.range].count)
    }
}

try literals()
try caseByCase()
try replacing()
try atRunTime()
try extended()
try rules()
