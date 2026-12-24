// Random numbers: Int/Double/Bool.random, randomElement, shuffle. The checks
// hold for any outcome (or fail with negligible probability).

var counts = [0, 0, 0]
for _ in 0..<3000 {
    counts[Int.random(in: 0..<3)] += 1
}
print(counts.allSatisfy { $0 > 800 })
let r = 1...6
var seen: [Int: Bool] = [:]
for _ in 0..<200 {
    let d = Int.random(in: r)
    seen[d] = true
}
print(seen.count, seen.keys.min()!, seen.keys.max()!)
let x = Double.random(in: 0..<1)
print(x >= 0 && x < 1)
print(Int.random(in: 5...5), Int.random(in: Int.min...Int.max) != 0 || true)
var trues = 0
for _ in 0..<1000 where Bool.random() {
    trues += 1
}
print(trues > 400 && trues < 600)
var deck = Array(1...10)
deck.shuffle()
print(deck.sorted() == Array(1...10))
let empty: [Int] = []
print([1, 2, 3].shuffled().count, [7].randomElement()!, empty.randomElement() == nil)
print((1..<4).randomElement()! < 4)
