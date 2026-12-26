// Tasks on several threads reuse large blocks of memory, their own and each
// other's: without that, this would take more than 4 GB.
func churn(_ seed: Int) -> [Int] {
    var kept: [Int] = []
    for i in 0..<200 {
        let block = [Int](repeating: seed + i, count: 100 + (seed * 311 + i * 97) % 10_000)
        if block[0] != seed + i || block[block.count - 1] != seed + i {
            print("overwritten")
        }
        kept = block
    }
    return kept
}

func round(_ n: Int) async -> Int {
    return await withTaskGroup(of: [Int].self) { group in
        for seed in 0..<16 {
            group.addTask { churn(n + seed) }
        }
        var total = 0
        for await block in group {
            for x in block {
                total += x
            }
        }
        return total
    }
}

var total = 0
for n in 0..<40 {
    total += await round(n)
}
print(total)
