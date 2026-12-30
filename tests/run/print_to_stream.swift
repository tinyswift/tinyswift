// `print(to:)` and `TextOutputStream`.
struct Out: TextOutputStream { var all = ""; mutating func write(_ string: String) { all += "<" + string + ">" } }
var o = Out(); print("a", 1, to: &o); print(o.all)
var s = ""; print("x", 2, separator: "-", terminator: "!", to: &s); print(s)
debugPrint("q", to: &s); print(s)
s.write("z")
s.write("z")
print(s)
