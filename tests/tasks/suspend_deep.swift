// Tasks suspended deep inside calls keep the values of every function they
// are in: numbers of each kind, text, arrays, optionals and objects, in
// nested loops, through closures, protocols, overrides and errors.
enum Problem: Error {
    case tooDeep(Int)
}

protocol Step {
    func run(_ n: Int) async throws -> Double
}

struct Half: Step {
    let by: Float
    func run(_ n: Int) async throws -> Double {
        await Task.yield()
        return Double(n) * Double(by)
    }
}

class Base: Step {
    var log: [String] = []
    func run(_ n: Int) async throws -> Double {
        log.append("base \(n)")
        await Task.yield()
        return Double(n)
    }
}

final class Limited: Base {
    let limit: Int
    init(limit: Int) {
        self.limit = limit
    }
    override func run(_ n: Int) async throws -> Double {
        if n >= limit {
            await Task.yield()
            throw Problem.tooDeep(n)
        }
        return try await super.run(n) + 0.5
    }
}

func descend(_ depth: Int, _ small: UInt8, _ flag: Bool, _ step: any Step) async throws -> (String, Double) {
    if depth == 0 {
        return ("", try await step.run(3))
    }
    let mark = flag ? "+" : "-"
    let below = try await descend(depth - 1, small &+ 77, !flag, step)
    await Task.yield()
    return (below.0 + mark + "\(small)", below.1 + 1)
}

func grid(_ id: Int, _ body: (Int, Int) async -> Int?) async -> [Int] {
    var out: [Int] = []
    var row = 0
    repeat {
        defer {
            row += 1
        }
        for column in stride(from: 4, to: 0, by: -1) {
            guard let v = await body(row, column) else {
                continue
            }
            if v > 60 {
                break
            }
            out.append(v + id)
            while out.count % 3 == 1 {
                await Task.yield()
                out.append(await body(0, 1) ?? -1)
            }
        }
    } while row < 4
    return out
}

func attempt(_ id: Int, _ step: any Step) async -> String {
    var text = "\(id):"
    for n in 1...4 {
        do {
            let (path, sum) = try await descend(n, UInt8(id), n % 2 == 0, step)
            text += " \(path) \(sum)"
            text += " \(try await step.run(n))"
        } catch Problem.tooDeep(let at) {
            await Task.yield()
            text += " deep \(at)"
        } catch {
            text += " ?"
        }
    }
    return text
}

func run() async {
    let limited = Limited(limit: 4)
    let steps: [any Step] = [Half(by: 0.25), Base(), limited, Limited(limit: 2)]
    var tasks: [Task<String, Never>] = []
    for (i, step) in steps.enumerated() {
        tasks.append(Task { await attempt(i + 1, step) })
    }
    let grids = (0..<3).map { id in
        Task {
            await grid(id * 100) { row, column in
                await Task.yield()
                return (row + column) % 3 == 0 ? nil : (row + id) * 10 + column * column
            }
        }
    }
    for t in tasks {
        print(await t.value)
    }
    for g in grids {
        print(await g.value)
    }
    print(limited.log.count, limited.log[limited.log.count - 1])
    let deep = Task { () -> Int in
        let r = try? await descend(300, 0, true, Half(by: 2))
        return (r?.0.count ?? 0) + Int(r?.1 ?? 0)
    }
    print(await deep.value)
}

await run()
