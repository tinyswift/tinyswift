// Several variables in one declaration, `let _`, and attributes and
// conditions about versions of other platforms.
let a = 1, b = "two", c: Double = 3
var list: [String: Int] = ["k": 1], other = list.count, last: Int? = nil
last = other
print(a, b, c, list, last ?? 0)

struct Point {
    let x, y: Int
    var name = "p", tags: [String] = []
    static let zero = Point(x: 0, y: 0), one = Point(x: 1, y: 1)
    private var hidden = 1, secret = 2

    init(x: Int, y: Int) {
        self.x = x
        self.y = y
    }

    var sum: Int { x + y + hidden + secret }
}
print(Point.zero.sum, Point.one.sum, Point.one.name, Point.one.tags)

class Node {
    weak var up: Node?, down: Node?
    final var id = 1, size: Int = 2
}
let node = Node(), leaf = Node()
node.down = leaf
print(node.up == nil, node.down === leaf, node.id + node.size)

class Noisy {
    let name: String
    init(_ name: String) { self.name = name }
    deinit { print("bye", name) }
}

func value(_ n: Int) -> Int {
    print("value", n)
    return n
}

let _ = Noisy("first")
let _: Noisy? = Noisy("second"), kept = Noisy("kept")
let _: UInt8 = 255
print("after", kept.name)

@available(macOS 10.15.4, iOS 13, *)
func later() -> Int {
    let one = value(1), two = value(one + 1), three = { () -> Int in
        let p = 1, q = 2
        return p + q
    }()
    let _ = value(9)
    var x, y: Int
    x = 4
    y = x + a
    var i = 0, j = 10
    while i < j { i += 1; j -= 1 }
    return one + two + three + i + x * y
}

@available(*, deprecated, message: "use later()")
@_semantics("optimize.no.crossmodule")
struct Old { @available(swift 5.1) var v = 7 }

if #available(macOS 10.15, *), a == 1 {
    print(later(), Old().v)
} else {
    print("never")
}
guard #available(iOS 13, *) else { fatalError() }
if #unavailable(tvOS 12) { print("never") }

func slow(_ n: Int) async -> Int { n * 2 }
func both() async -> Int {
    async let p = slow(1), q = slow(2)
    return await p + q
}
print(await both())
