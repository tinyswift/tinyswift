// A small integer-only simulation: robots on a grid with commands,
// using structs, enums with payloads, optionals, inout and switch.

enum Heading: Int {
    case north = 0, east, south, west

    func turned(_ steps: Int) -> Heading {
        Heading(rawValue: ((rawValue + steps) % 4 + 4) % 4)!
    }
}

enum Command {
    case forward(Int)
    case turn(right: Bool)
    case jump(x: Int, y: Int)
    case halt
}

struct Position: Equatable {
    var x = 0
    var y = 0
}

struct Robot {
    var id: UInt8
    var at = Position()
    var heading = Heading.north
    var odometer: UInt16 = 0
    var halted = false

    mutating func run(_ c: Command) {
        guard !halted else { return }
        switch c {
        case .forward(let n) where n > 0:
            for _ in 1...n {
                step()
            }
        case .forward:
            break
        case .turn(right: let right):
            heading = heading.turned(right ? 1 : -1)
        case let .jump(x, y):
            at = Position(x: x, y: y)
        case .halt:
            halted = true
        }
    }

    mutating func step() {
        switch heading {
        case .north: at.y += 1
        case .east: at.x += 1
        case .south: at.y -= 1
        case .west: at.x -= 1
        }
        odometer &+= 1
    }
}

func manhattan(_ a: Position, _ b: Position) -> Int {
    abs(a.x - b.x) + abs(a.y - b.y)
}

func consider(_ r: Robot, _ p: Position, _ best: inout (id: UInt8, d: Int)?) {
    if r.halted { return }
    let d = manhattan(r.at, p)
    if best == nil || d < best!.d {
        best = (r.id, d)
    }
}

func nearest(_ robots: (Robot, Robot, Robot), to p: Position) -> UInt8? {
    var best: (id: UInt8, d: Int)? = nil
    consider(robots.0, p, &best)
    consider(robots.1, p, &best)
    consider(robots.2, p, &best)
    return best?.id
}

func clamp(_ v: inout Int, _ lo: Int, _ hi: Int) {
    v = max(lo, min(hi, v))
}

func mix(_ h: UInt32, _ v: Int) -> UInt32 {
    (h ^ UInt32(truncatingIfNeeded: v)) &* 16777619
}

func checksum(_ a: Int, _ b: Int, _ c: Int, _ d: Int = -1) -> UInt32 {
    mix(mix(mix(mix(2166136261, a), b), c), d)
}

func run() {
    var a = Robot(id: 1)
    var b = Robot(id: 2, heading: .east)
    var c = Robot(id: 3, at: Position(x: -5, y: 5))
    let program: (Command, Command, Command, Command, Command) =
        (.forward(3), .turn(right: true), .forward(2), .jump(x: 10, y: -2), .forward(0))
    a.run(program.0)
    a.run(program.1)
    a.run(program.2)
    b.run(program.0)
    b.run(.turn(right: false))
    b.run(.forward(4))
    c.run(program.3)
    c.run(.halt)
    c.run(program.0)
    print(a.at, a.heading, a.odometer)
    print(b.at, b.heading, b.odometer)
    print(c.at, c.halted, c.heading.turned(-3))

    let target = Position(x: 2, y: 3)
    print(nearest((a, b, c), to: target) ?? 0, nearest((c, c, c), to: target) == nil)

    var v = 42
    clamp(&v, 0, 10)
    var w = -7
    clamp(&w, -5, 5)
    print(v, w, a.at == Position(x: 2, y: 3), a.at != b.at)

    var spin = Robot(id: 9)
    outer: for i in 0..<10 {
        for j in 0..<4 {
            spin.run(.turn(right: j % 2 == 0))
            spin.run(.forward(i))
            if spin.odometer > 40 { break outer }
        }
    }
    print(spin.at, spin.odometer, spin.heading)

    var tiny: UInt16 = 65530
    tiny &+= 10
    let shifted = (Int8(-64) >> 3, UInt8(200) << 1, 1 << 62, -1 >> 70, Int16(1) << -2)
    print(tiny, shifted, Int32.min, UInt32.max &+ 1)
    print(checksum(1, 2, 3), checksum(4, 5, 6, 7))
}

run()
