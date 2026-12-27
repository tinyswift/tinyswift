// A task that a function starts while it changes a variable in place sees
// the variable as it is once the function is done.

final class Store {
    var items = [1, 2, 3]
    var names = ["a": [1]]
    var seen: [Task<Int, Never>] = []

    func fill(_ list: inout [Int], _ n: Int) {
        for i in 0..<n {
            list.append(i)
        }
        seen.append(Task { self.items.count })
        for i in 0..<n {
            list.append(i)
        }
    }

    func grow(_ n: Int) {
        fill(&items, n)
        fill(&names["a", default: []], n)
    }
}

struct Log {
    var lines: [String] = []

    mutating func add(_ line: String) -> Task<Int, Never> {
        lines.append(line + "!")
        let t = Task { @MainActor in log.lines.count }
        lines.append(line + "?")
        return t
    }
}

@MainActor var log = Log()

let store = Store()
store.grow(20)
for t in store.seen {
    print(await t.value)
}
print(store.items.count, store.names["a"]!.count)
let t = log.add("x")
print(await t.value, log.lines)
