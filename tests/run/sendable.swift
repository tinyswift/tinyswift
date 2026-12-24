// `Sendable`: values that may cross concurrency domains. Structs and enums
// of `Sendable` members are `Sendable` implicitly; a class must be `final`
// with only `let` properties to declare it (or say `@unchecked Sendable`).

struct Point: Sendable {
    var x: Int
    var y: Int
}

enum Message: Sendable {
    case text(String)
    case move(Point)
}

final class Config: Sendable {
    let name: String
    let retries: Int

    init(name: String, retries: Int) {
        self.name = name
        self.retries = retries
    }
}

// Guarded by convention, not by the compiler.
final class Counter: @unchecked Sendable {
    var count = 0
}

actor Ledger {
    var entries: [String] = []

    func add(_ e: String) {
        entries.append(e)
    }

    func count() -> Int {
        return entries.count
    }
}

struct Pair<A, B> {
    var first: A
    var second: B
}

func describe<T: Sendable>(_ value: T) -> String {
    return "sendable"
}

func run() async {
    let config = Config(name: "fetch", retries: 3)
    let task = Task { () -> Point in
        return Point(x: config.retries, y: config.name.count)
    }
    let p = await task.value
    print(p.x, p.y)
    let ledger = Ledger()
    await ledger.add("a")
    await ledger.add("b")
    print(await ledger.count())
    let messages: [Message] = [.text("hi"), .move(p)]
    print(messages.count, describe(messages), describe(Pair(first: 1, second: "x")))
    let counter = Counter()
    counter.count += 1
    print(describe(counter), describe(ledger), describe(config), counter.count)
}

await run()
