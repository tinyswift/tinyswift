// One-sided ranges, in patterns, loops and as values.
func size(_ n: Int) -> String {
    switch n {
    case ..<0: return "negative"
    case 0: return "zero"
    case 1...9: return "small"
    case 10..<100: return "medium"
    case 100...: return "large"
    default: return "?"
    }
}
print(size(-4), size(0), size(9), size(50), size(100))
func grade(_ c: Character) -> Int {
    switch c {
    case "a"..."f": return 1
    case "g"..<"n": return 2
    case "x"...: return 4
    case ...Character("w"): return 3
    default: return 0
    }
}
print(grade("a"), grade("n"), grade("m"), grade("z"))
switch "kiwi" + "s" {
case ..<"b": print("a")
case "k"...: print("k and on")
default: print("between")
}
switch 2.5 {
case ...1.0: print("low")
case 2...: print("high")
default: print("mid")
}
switch (3, 7) {
case (..<3, _): print("x")
case (3..., ...7): print("y")
default: print("z")
}
for i in 7... {
    if i > 9 { break }
    print(i)
}
for i in 7... where i % 2 == 0 {
    if i > 10 { break }
    print("even", i)
}
let from = 3...
print(from.contains(5), from.contains(2), (..<3).contains(3), (...3).contains(3), ("b"...).contains("a"))
var steps = 0
for i in from { steps += i; if i == 5 { break } }
print(steps, from.lowerBound, (...2.5).upperBound)
print(zip(1..., ["a", "b"]).map { "\($0)\($1)" })
let xs = [1, 2, 3, 4]
print(xs[1...], xs[..<2], xs[...2])
print(zip(["x", "y"], 5...).map { "\($0)\($1)" })
for i in (3...).prefix(2) { print(i) }
print((10...).first(where: { $0 % 7 == 0 }) ?? 0)
