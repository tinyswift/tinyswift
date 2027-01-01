// `Sendable` types that hold `@Sendable` functions.

typealias Handler = @Sendable (Int) -> String

struct Step<In: Sendable, Out: Sendable>: Sendable {
    let run: @Sendable (In) async throws -> Out

    func then<Next: Sendable>(_ next: Step<Out, Next>) -> Step<In, Next> {
        Step<In, Next> { try await next.run(self.run($0)) }
    }
}

struct Route: Sendable {
    let path: String
    let handler: Handler
    var before: (@Sendable () -> Void)?
    var after: [@Sendable (String) -> Void] = []
}

enum Job: Sendable {
    case count(Int)
    case work(name: String, @Sendable () -> Int)

    func result() -> Int {
        switch self {
        case .count(let n): n
        case .work(_, let f): f()
        }
    }
}

final class Clock: Sendable {
    let now: @Sendable () -> Int
    init(now: @escaping @Sendable () -> Int) { self.now = now }
}

struct Failure: Error {}

let parse = Step<String, Int> {
    guard let n = Int($0) else { throw Failure() }
    return n
}
let show = parse.then(Step { $0 * 2 }).then(Step { "<\($0)>" })
for s in ["21", "x"] {
    do {
        print(try await show.run(s))
    } catch {
        print("failed", error is Failure)
    }
}

var route = Route(path: "/", handler: { "page \($0)" })
print(route.handler(1), route.before == nil)
route.before = { print("before") }
route.after.append { print("after", $0) }
route.before?()
route.after.forEach { $0(route.path) }

let jobs: [Job] = [.count(1), .work(name: "a", { 20 }), .count(300)]
let total = await withTaskGroup(of: Int.self) { group in
    for job in jobs {
        group.addTask { job.result() }
    }
    var sum = 0
    for await n in group {
        sum += n
    }
    return sum
}
print(total)

let clock = Clock { 7 }
let ticks = await withTaskGroup(of: Int.self) { group in
    for i in 1...3 {
        group.addTask { clock.now() * i }
    }
    return await group.reduce(0, +)
}
print(ticks)

infix operator >>>: AdditionPrecedence

extension Step {
    static func >>> <Next: Sendable>(a: Self, b: Step<Out, Next>) -> Step<In, Next> { a.then(b) }
}

let chained = parse >>> Step { $0 + 1 } >>> Step { [$0, $0 * $0] }
print(try await chained.run("4"))

struct Timed: Hashable {
    var name: String
    var cost = Duration.milliseconds(5)
}
print(Set([Timed(name: "a"), Timed(name: "a"), Timed(name: "a", cost: .seconds(1))]).count)
