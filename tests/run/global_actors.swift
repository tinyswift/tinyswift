// Global actors, `MainActor.run`, priorities and clocks.
@globalActor
actor Storage {
    static let shared = Storage()
}

enum Data {
    @Storage static var rows: [String] = []
}

@Storage func add(_ row: String) -> Int {
    Data.rows.append(row)
    return Data.rows.count
}

@Storage
final class Table {
    var count = 0
    func insert() {
        count += 1
    }
}

struct Page {
    @Storage var title: String { "page \(Data.rows.count)" }
}

@MainActor func onMain() -> String {
    return "main"
}

print(await add("a"), await add("b"))
let table = await Table()
await table.insert()
await table.insert()
print(await table.count, await Data.rows)
print(await Page().title)
let stored = Task { @Storage in
    Data.rows.append("c")
    return Data.rows.count
}
print(await stored.value)

let where_ = await MainActor.run { onMain() }
print(where_)
await MainActor.run {
    print("on the main actor")
}

// Sleeping by a clock.
let clock = ContinuousClock()
let start = clock.now
try await clock.sleep(for: .milliseconds(2))
try await clock.sleep(until: start + .milliseconds(4))
try await Task.sleep(until: .now + .milliseconds(2), clock: .continuous)
try await Task.sleep(for: .milliseconds(1), tolerance: .milliseconds(1))
print(clock.now - start >= .milliseconds(6), start.duration(to: .now) >= .milliseconds(6))
let slept = try await clock.measure {
    try await Task.sleep(for: .milliseconds(3))
}
print(slept >= .milliseconds(3))
var later = SuspendingClock().now
later += .seconds(1)
print(later > SuspendingClock().now, later - .seconds(1) < later)

let task = Task(priority: .high) { 1 }
print(await task.value)
print(TaskPriority.high > .low, TaskPriority.background < .medium, TaskPriority.userInitiated == .high)
