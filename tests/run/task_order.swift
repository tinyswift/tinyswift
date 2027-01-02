// When tasks start: the code that makes one goes on first.

@MainActor
final class Model {
    var loads = 0
    func load() {
        Task {
            loads += 1
            print("loaded", loads)
        }
        print("loading", loads)
    }
}

let model = Model()
model.load()
model.load()
print("between")
await Task.yield()
await Task.yield()
print(model.loads)

@MainActor
final class Log {
    var order: [Int] = []
    func several() async -> [Int] {
        let tasks = (1...3).map { i in
            Task { order.append(i) }
        }
        order.append(0)
        for task in tasks {
            await task.value
        }
        return order
    }
}
print(await Log().several())

@MainActor
func inner() async {
    let task = Task {
        print("inside")
    }
    print("outside")
    await task.value
    print("after")
}
await inner()

// The program ends before this one starts.
Task {
    print("never")
}
