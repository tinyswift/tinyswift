// Loops over characters, comparing parts of text, and replacing in text.
func numbered(_ text: String) -> [String] {
    var out: [String] = []
    for (i, c) in text.enumerated() {
        out.append("\(i)\(c)")
    }
    return out
}

func firstVowel(_ text: String) -> Character? {
    for c in text {
        if "aeiou".contains(c) {
            return c
        }
    }
    return nil
}

var text = "héllo\r\nwörld e\u{301}"
for c in text {
    text.append(c)
    if c == "w" {
        continue
    }
    print(c == "\r\n" ? "nl" : "\(c)", terminator: "|")
}
print(text.count, numbered("aé"), firstVowel("xyzé") ?? "-", firstVowel("bcde") ?? "-")

var kept: [Character] = []
for c in "abca" {
    kept.append(c)
    var s = String(c)
    s += "!"
    s.append(c)
    print(s, terminator: " ")
}
print(kept, Set(kept).count, kept[0] == kept[3], "xyz".last!, "\0a".first! == "\0")
outer: for a in "ab" {
    for b in "xy" {
        if b == "y" {
            continue outer
        }
        print(a, b)
    }
}

// Parts of text are equal when they look the same.
func same(_ a: Substring, _ b: Substring) -> Bool {
    a == b
}
let words = "caf\u{e9} cafe\u{301} cafe caf abc abd e\u{301} e".split(separator: " ")
for a in words {
    print(words.map { a == $0 ? "1" : "0" }.joined())
}
print(same("", ""), same("", "a"), same("abc".dropLast(), "xab".dropFirst()), words[2] == "cafe", words[3] != "caf")

// Only whole characters are replaced.
print("cafe\u{301} cafe".replacing("cafe", with: "tea"), "a\r\nb\nc".replacing("\n", with: "N").count)
print("aaaa".replacing("aa", with: "b"), "a-b-c-".replacing("-", with: ""), "xyz".replacing("q", with: "r"))
print("caf\u{e9}".replacing("e\u{301}", with: "E"), "abab".replacing("ab", with: "abab"))
print("one\r\ntwo\r\n".replacing("\r\n", with: "|"), "".replacing("a", with: "b").isEmpty)
print("a\u{301}a".replacing("a", with: "b").unicodeScalars.count)
