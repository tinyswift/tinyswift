// Builds a text of 2 million words, then counts them with a dictionary.
let vocabulary = ["alpha", "beta", "gamma", "delta", "epsilon", "zeta", "eta", "theta", "iota", "kappa"]
var seed = 42
var counts: [String: Int] = [:]
for _ in 0..<2_000_000 {
    seed = (seed &* 1_103_515_245 &+ 12345) & 0x7fff_ffff
    let word = vocabulary[seed % vocabulary.count] + String(seed % 100)
    counts[word, default: 0] += 1
}
var best = ""
var bestCount = 0
for (word, n) in counts where n > bestCount || n == bestCount && word < best {
    best = word
    bestCount = n
}
print(counts.count, best, bestCount)
