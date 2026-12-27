// A task that is suspended while it changes a variable: the others can
// still read the variable (its old value or the new one, by back end).
struct Counts {
    var all: [Int] = [1, 2, 3]
    var name = "counts"
}

final class Box {
    var counts = Counts()
    var table = ["a": [1]]
}

func grow(_ xs: inout [Int]) async {
    for i in 0..<5 {
        xs.append(i * 10)
        await Task.yield()
    }
}

extension Counts {
    mutating func rename(_ n: Int) async {
        name += " \(n)"
        await Task.yield()
        name += "!"
        all = [n]
        await Task.yield()
    }
}

func watch(_ box: Box) async {
    for i in 0..<8 {
        let noise = [i, i + 1, i + 2].map { $0 * 7 }
        let all = box.counts.all
        let sound = all == [7] || Array(all[0..<3]) == [1, 2, 3]
        print(sound, box.counts.name.hasPrefix("counts"), (box.table["a"] ?? [1])[0], noise.count)
        await Task.yield()
    }
}

func run() async {
    let box = Box()
    let watcher = Task { await watch(box) }
    await grow(&box.counts.all)
    await box.counts.rename(7)
    await grow(&box.table["a", default: []])
    await watcher.value
    print(box.counts.all, box.counts.name, box.table["a", default: []])
}

await run()
