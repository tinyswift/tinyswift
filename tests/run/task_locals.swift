// Task-local values: seen by what runs inside `withValue`, in the task and
// in those it starts.
enum Trace {
    @TaskLocal static var id = 0
    @TaskLocal static var user: String?
    @TaskLocal static var path: [String] = []
}

func show(_ what: String) {
    print(what, Trace.id, Trace.user ?? "nobody", Trace.path)
}

func step(_ name: String, _ body: () async -> Void) async {
    await Trace.$path.withValue(Trace.path + [name]) {
        await body()
    }
}

struct Failed: Error {}

show("start")
Trace.$id.withValue(5) {
    show("inside")
    Trace.$user.withValue("ada") {
        show("both")
        Trace.$id.withValue(6) {
            show("again")
        }
    }
    show("after")
}
show("outside")

let doubled = Trace.$id.withValue(21) { Trace.id * 2 }
print(doubled)
do {
    try Trace.$id.withValue(9) {
        show("throws")
        throw Failed()
    }
} catch {
    show("caught")
}

await Trace.$id.withValue(7) {
    await Task.yield()
    show("waiting")
    // Tasks start with the values of the task that starts them.
    await Task { show("task") }.value
    await Task.detached { show("detached") }.value
    async let child: Void = show("child")
    await child
    await withTaskGroup(of: Int.self) { group in
        for i in 1...3 {
            group.addTask { Trace.id + i }
        }
        var sum = 0
        for await x in group {
            sum += x
        }
        print("group", sum)
    }
}

await step("a") {
    await step("b") {
        show("nested")
    }
    show("one")
}

// Two tasks that take turns each have their own.
let first = Task {
    await Trace.$id.withValue(1) {
        for _ in 0..<3 {
            await Task.yield()
        }
        return Trace.id
    }
}
let second = Task {
    await Trace.$id.withValue(2) {
        for _ in 0..<3 {
            await Task.yield()
        }
        return Trace.id
    }
}
print(await first.value, await second.value, Trace.id)
