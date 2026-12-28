// Counts primes below 6 million by trial division, in 64 tasks.
func isPrime(_ n: Int) -> Bool {
    if n < 2 {
        return false
    }
    var d = 2
    while d * d <= n {
        if n % d == 0 {
            return false
        }
        d += 1
    }
    return true
}

func countPrimes(from start: Int, to end: Int) async -> Int {
    var count = 0
    for n in start..<end where isPrime(n) {
        count += 1
    }
    return count
}

let tasks = 64
let size = 6_000_000 / tasks
let total = await withTaskGroup(of: Int.self) { group in
    for i in 0..<tasks {
        group.addTask { await countPrimes(from: i * size, to: (i + 1) * size) }
    }
    var sum = 0
    for await n in group {
        sum += n
    }
    return sum
}
print(total)
