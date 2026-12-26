// Each task has its own accesses in progress: one that is suspended during
// an access does not stop the others, nor end theirs.
final class Box {
    var n = 1
}

let box = Box()
let other = Box()

func hold(_ n: inout Int, _ read: () -> Int) async {
    n += read()
    try? await Task.sleep(nanoseconds: 20_000_000)
    n += read()
}

func pair() async {
    let a = Task { await hold(&box.n) { other.n } }
    let b = Task {
        await hold(&other.n) { 1 }
        print("during", box.n > 0)
    }
    await a.value
    await b.value
    await hold(&box.n) { 0 }
    print("done", other.n)
}

await pair()
