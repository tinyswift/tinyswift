// flags: -lc
// Initializers of numbers and text with labels, as functions.

print(["x", "y"].map(String.init(describing:)), [1, 2].map(String.init(describing:)))
print(["a"].map(String.init(reflecting:)))
print([300, 5].map(UInt8.init(truncatingIfNeeded:)), [300, 5].map(UInt8.init(clamping:)))
print([300, 5].map(UInt8.init(exactly:)), [1.5, 2].map(Int.init(exactly:)))
print([-1].map(UInt.init(bitPattern:)))

let words = ["swift", "été"].map { $0.withCString(String.init(cString:)) }
print(words)

struct P {
    var x = 0
    var y = 0

    init(x: Int) {
        self.x = x
    }

    init(y: Int) {
        self.y = y
    }
}

let made = [3].map(P.init(y:))
print(made[0].x, made[0].y)
let parse: (String, Int) -> Int? = Int.init(_:radix:)
print(parse("ff", 16) ?? 0)
