// Ranges of Double: membership, bounds, clamping and switch patterns.

let unit = 0.0...1.0
print(unit.contains(0.5), unit.contains(1.0), unit.contains(1.5))
let half = 0.0..<0.5
print(half.contains(0.5), half.lowerBound, half.upperBound, half.isEmpty)
let x = 2.5
let r = 1.0...x
print(r.contains(2.0), r)
print((0.2..<0.8).clamped(to: 0.5..<1.0))
func grade(_ score: Double) -> String {
    switch score {
    case 0.9...1.0:
        return "A"
    case 0.8..<0.9:
        return "B"
    default:
        return "C"
    }
}
print(grade(0.95), grade(0.85), grade(0.1))
