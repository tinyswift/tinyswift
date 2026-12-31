// Computed properties that conditions change.
struct Room {
    var items: Set<Int>
    var queue: [Int]
}

struct World {
    var rooms = [Room(items: [1, 2], queue: [5, 6, 7])]
    var here: Room {
        get { rooms[0] }
        set { rooms[0] = newValue }
    }

    mutating func take(_ x: Int) -> Bool {
        guard here.items.remove(x) != nil else { return false }
        return true
    }

    mutating func drain() -> [Int] {
        var all: [Int] = []
        while let x = here.queue.popLast(), x != 5 {
            if x == 7 { continue }
            all.append(x)
        }
        return all
    }
}

var world = World()
print(world.take(1), world.take(1), world.here.items)
print(world.drain(), world.here.queue)
if world.here.items.insert(4).inserted {
    print("new", world.here.items.count)
}
let limit = 3
if limit > 2, world.here.items.remove(4) != nil {
    print("gone", world.here.items)
}
if world.here.items.remove(9) != nil {
    print("never")
} else if world.here.items.remove(2) != nil {
    print("second", world.here.items)
} else {
    print("none")
}
world.here.queue = [1, 2, 3]
while !world.here.queue.isEmpty {
    switch world.here.queue.removeFirst() {
    case 2: print("two")
    case let n: print(n)
    }
}
func first(_ w: inout World) -> Int {
    guard limit == 3, let x = w.here.queue.popLast() else { return -1 }
    return x
}
print(first(&world))
world.here.queue += [8, 9]
print(first(&world), world.here.queue)

// A literal or an implicit member that comes first in `? :`.
let size: UInt = 7
let big = size > 5
print(big ? 1 : size, Int(big ? 1 : size), Double(big ? size : 1), Double(big ? 1 : 2.5))
let known: Set<Int> = [2]
let letter: Character = "a"
print(big ? [3] : known, big ? "x" : letter, big ? [] : [4], big ? [] : Array(known))
enum Mode { case light, dark }
let mode = Mode.light
print(big ? .dark : mode)
let part: Double? = big ? 1.0 : limit > 5 ? -1 : nil
print(part ?? 0.0)
let maybe: Int? = big ? 1 : nil
print(maybe ?? 0, (big ? nil : maybe) as Any)
