// Code marked `@MainActor` stays on the main thread, and so do the tasks
// that use it; the program's other tasks run on all cores.
@MainActor
final class Progress {
    var done = 0
    func step() -> Int {
        done += 1
        return done
    }
}

@MainActor
var messages: [String] = []

@MainActor
func say(_ s: String) {
    messages.append(s)
}

func busy(_ n: Int) -> Int {
    var x = n
    for _ in 0..<20_000 {
        x = (x &* 1_103_515_245 &+ 12_345) % 2_147_483_648
    }
    return x
}

func roll() -> Bool {
    let n = Int.random(in: 1...6)
    return n >= 1 && n <= 6 && Double.random(in: 0..<1) < 1
}

let one = busy(1)
let same = await withTaskGroup(of: Bool.self) { group in
    for _ in 0..<64 {
        group.addTask { busy(1) == one }
        group.addTask { roll() }
    }
    var all = true
    for await ok in group {
        all = all && ok
    }
    return all
}
print("same", same)

let progress = Progress()
await withTaskGroup(of: Void.self) { group in
    for i in 0..<100 {
        group.addTask {
            let n = await progress.step()
            if n % 50 == 0 {
                await say("step \(n)")
            }
        }
        group.addTask { @MainActor in
            messages.append("task \(i)")
        }
    }
}
print(progress.done, messages.count)
