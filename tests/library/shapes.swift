struct Vec2 {
    var x: Double
    var y: Double
}

struct Pair<A, B> {
    var first: A
    var second: B
}

struct Shape {
    var tag: UInt8
    var corners: (Vec2, Vec2)
    var mixed: (Int16, Float)
    var next: UnsafeMutablePointer<Shape>?
    var name: UnsafePointer<UInt8>?
    var data: UnsafeMutableRawPointer
    var on: Bool
}

enum Counter {
    static var calls = 100
}

final class Node {
    var children: [Node] = []
    let label: String

    init(_ label: String) {
        self.label = label
    }

    func size() -> Int {
        return children.reduce(1) { $0 + $1.size() }
    }
}

@_extern(c, "triple") func triple(_ n: Int32) -> Int32

@_cdecl("geo_add")
func add(_ a: Vec2, _ b: Vec2) -> Vec2 {
    return Vec2(x: a.x + b.x, y: a.y + b.y)
}

@_cdecl("geo_flip")
func flip(_ s: Shape, _ on: Bool) -> Shape {
    var r = s
    r.corners = (s.corners.1, s.corners.0)
    r.mixed.0 += 1
    r.tag &+= 1
    r.on = !on
    r.next = nil
    return r
}

@_cdecl("geo_not")
func not(_ b: Bool) -> Bool {
    return !b
}

@_cdecl("geo_small")
func small(_ a: Int8, _ b: UInt8, _ c: Int32, _ d: UInt32, _ e: Float, _ f: Double, _ g: UInt64, _ h: Int16) -> Int32 {
    print(a, b, c, d, e, f, g, h)
    return c &- 1
}

@_cdecl("geo_float")
func half(_ e: Float) -> Float {
    return e / 2
}

@_cdecl("geo_byte")
func byte(_ e: Int) -> UInt8 {
    return UInt8(truncatingIfNeeded: e)
}

@_cdecl("geo_sum")
func sum(_ p: UnsafePointer<Int32>, _ n: Int) -> Int {
    var all: [Int] = []
    for i in 0..<n {
        all.append(Int(p[i]))
    }
    return all.reduce(0, +)
}

@_cdecl("geo_last")
func last(_ s: UnsafeMutablePointer<Shape>) -> UnsafeMutablePointer<Shape> {
    var at = s
    while let n = at.pointee.next {
        at = n
    }
    at.pointee.on = true
    return at
}

@_cdecl("geo_swap")
func swapped(_ p: Pair<Int32, Double>) -> Pair<Double, Int32> {
    return Pair(first: p.second, second: p.first)
}

@_cdecl("geo_greet")
func greet(_ times: Int) {
    Counter.calls += 1
    let words = ["hello", "from", "Swift"]
    for i in 0..<times {
        print("\(i):", words.joined(separator: " "), Counter.calls)
    }
}

@_cdecl("geo_tree")
func tree() -> Int {
    let root = Node("root")
    for i in 0..<10 {
        root.children.append(Node("n\(i)"))
    }
    return root.size()
}

@_cdecl("geo_triple")
func viaC(_ n: Int32) -> Int32 {
    print("before")
    let r = triple(n)
    print("after")
    return r
}

@_cdecl("geo_raw")
func raw(_ p: UnsafeMutableRawPointer) -> UnsafeMutableRawPointer {
    return p
}
