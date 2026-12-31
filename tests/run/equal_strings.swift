// Strings are equal when they show the same characters, however these are
// encoded, and in order by their scalars in NFC.
let a = "e\u{301}", b = "é"
print(a == b, a.hashValue == b.hashValue, Set([a, b]).count, [a: 1][b] as Any)
print("e\u{301}x".hasPrefix("e"), "xe\u{301}".hasSuffix("\u{301}"), "e\u{301}x".contains("e"), "cafe\u{301}".hasSuffix("é"), "cafe\u{301}!".contains("é"))
print(a.first! == b.first!, "cafe\u{301}s".firstIndex(of: "é") != nil, "cafe\u{301}s".split(separator: "é").count)
print(a < "f", b < "f", a < b, b < a, [a, "f", b, "e"].sorted().map(\.utf8.count))
switch a { case "é": print("same") default: print("differs") }
print("\u{212A}" == "K", "\u{1112}\u{1161}\u{11ab}" == "한", "a\u{315}\u{300}" == "a\u{300}\u{315}")
print(Substring(a) == "é", a.unicodeScalars.count, a.utf8.count)
var word = "cafe"
word += "\u{301}"
print(word == "café", word.count, word.contains("e"), "naïve".contains("i"), "\u{1F468}\u{200D}\u{1F469}".contains("\u{1F468}"))
struct Name: Hashable { let first: String }
print(Name(first: word) == Name(first: "café"), Set([Name(first: word), Name(first: "café")]).count, Set<Character>(["é", "e\u{301}"]).count)
let texts: [(String, String)] = [
    ("\u{3099}", "\u{3099}"),
    ("\u{30ac}\u{2126}", "\u{30ac}\u{3a9}"),
    ("", ""),
    ("\u{302}\u{f73}\u{300}", "\u{2126}\u{f72}\u{f73}\u{2126}\u{11a8}"),
    ("\u{1ec7}\u{300}\u{1f600}\u{1ec7}\u{f71}", "\u{65}\u{323}\u{302}\u{300}\u{1f600}\u{65}\u{f71}\u{323}\u{302}"),
    ("", ""),
    ("", "\u{45}\u{345}\u{fb1d}\u{65}"),
    ("\u{2126}\u{30ac}", "\u{3a9}\u{30ac}"),
    ("\u{b47}\u{20}\u{ac00}", "\u{b47}\u{20}\u{1100}\u{1161}"),
    ("\u{ac01}\u{e8}\u{1100}\u{6b}", "\u{301}\u{302}\u{1d165}"),
    ("\u{fb1d}\u{1f600}\u{345}", "\u{5d9}\u{5b4}\u{1f600}\u{345}"),
    ("\u{30ab}\u{958}\u{f72}", "\u{30ab}\u{915}\u{93c}\u{f72}"),
    ("\u{300}\u{915}\u{1d165}\u{65}", "\u{300}\u{915}\u{1d165}\u{30ac}"),
    ("\u{78}\u{c5}\u{78}\u{93c}\u{f72}", "\u{78}\u{c5}\u{78}\u{93c}\u{30ab}"),
    ("", ""),
    ("\u{1f600}", "\u{30ab}"),
    ("\u{315}\u{e9}", "\u{2126}\u{75}\u{958}\u{df}\u{6f}"),
    ("\u{1ec7}\u{65}\u{315}", "\u{65}\u{323}\u{302}\u{65}\u{315}"),
    ("\u{e9}\u{45}\u{30ac}", "\u{e9}\u{45}\u{30ac}"),
    ("", ""),
    ("\u{915}\u{f73}\u{327}\u{1fc1}", ""),
    ("\u{61}\u{6f}", "\u{45}\u{212a}\u{11a7}\u{315}"),
    ("\u{302}\u{1ec7}\u{78}\u{45}", "\u{302}\u{1ec7}\u{78}\u{915}"),
    ("\u{1100}\u{e8}", "\u{1100}\u{1161}"),
    ("\u{344}\u{f71}\u{1161}", "\u{f71}\u{308}\u{301}\u{1161}"),
    ("\u{1d165}\u{f73}\u{6b}\u{672c}", "\u{1d165}\u{f73}\u{6b}\u{df}"),
    ("\u{327}\u{ac00}\u{1f600}\u{b56}", "\u{327}\u{ac00}\u{1f600}\u{b56}"),
    ("\u{ac00}\u{302}", "\u{1100}\u{1161}\u{302}"),
    ("\u{915}\u{61}\u{20}\u{11a7}", "\u{915}\u{61}\u{20}\u{93c}"),
    ("", ""),
    ("\u{1f600}\u{e8}\u{41}\u{1f600}", "\u{1f600}\u{e8}\u{41}\u{1f600}"),
    ("\u{958}\u{1d165}\u{958}", "\u{915}\u{93c}\u{1d165}\u{915}\u{93c}"),
    ("\u{9c7}\u{3a9}", ""),
    ("\u{65}\u{1100}\u{302}\u{1f600}\u{344}", "\u{93c}\u{212b}\u{1100}\u{212b}"),
    ("\u{9be}\u{1100}", "\u{9be}\u{302}"),
    ("\u{20}\u{1161}", ""),
    ("\u{1d165}\u{9c7}\u{e8}\u{345}", "\u{1d165}\u{9c7}\u{65}\u{300}\u{345}"),
    ("\u{df}\u{327}\u{323}\u{93c}\u{212b}", "\u{df}\u{93c}\u{327}\u{323}\u{c5}"),
    ("\u{78}\u{6b}\u{6b}\u{30ac}\u{93c}", "\u{78}\u{6b}\u{6b}\u{30ac}\u{1d165}"),
    ("\u{ac01}", "\u{c5}"),
    ("", ""),
    ("\u{301}\u{30ab}\u{ac01}\u{327}\u{300}", "\u{301}\u{30ab}\u{ac01}\u{327}\u{300}"),
    ("", ""),
    ("\u{93c}", "\u{30ab}"),
    ("\u{327}", "\u{327}"),
    ("\u{75}\u{df}\u{672c}\u{958}\u{3099}", "\u{f71}\u{20}"),
    ("\u{344}\u{958}", "\u{308}\u{301}\u{915}\u{93c}"),
    ("\u{11a7}\u{30ab}", "\u{11a7}\u{30ab}"),
    ("\u{1ec7}\u{212a}\u{61}", "\u{65}\u{323}\u{302}\u{4b}\u{61}"),
    ("\u{1fc1}\u{ac00}\u{f73}\u{b47}", "\u{344}\u{9be}\u{1d158}\u{9c7}\u{f71}"),
    ("\u{f72}\u{915}", "\u{f72}\u{6f}"),
    ("\u{315}\u{e9}\u{df}\u{323}", "\u{1fc1}\u{212a}\u{ac00}\u{30ab}\u{41}"),
    ("", ""),
    ("", "\u{323}\u{1d158}"),
    ("", ""),
    ("\u{41}\u{672c}\u{e9}", "\u{41}\u{672c}\u{65}\u{301}"),
    ("\u{f72}\u{2126}", "\u{f72}\u{41}"),
    ("\u{300}\u{212a}", ""),
    ("\u{323}", "\u{323}"),
    ("\u{61}", "\u{61}"),
]
var signs = ""
for (x, y) in texts { signs += x == y ? "=" : x < y ? "<" : ">" }
print(signs)
