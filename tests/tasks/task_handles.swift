// `Task` values are `Sendable`: tasks may return and share them, also before
// anything else in the program has used one.
let first = Task { return 1 }
let outer = Task { return first }
print(await outer.value.value)

func chain(_ n: Int) -> Task<Int, Never> {
    let start = Task { n }
    return Task {
        let handles = [start, Task { n + 1 }]
        var sum = 0
        for h in handles {
            sum += await h.value
        }
        return sum
    }
}

print(await chain(20).value)
