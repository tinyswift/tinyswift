// `MutableSpan` changes the elements of an array in place (Swift 6.2).
struct Point {
    var x: Int
    var name: String
}

func double(_ s: inout MutableSpan<Int>) {
    for i in s.indices {
        s[i] *= 2
    }
}

func sum(_ s: Span<Int>) -> Int {
    var total = 0
    for i in s.indices {
        total += s[i]
    }
    return total
}

func fill(_ xs: inout [String], with s: String) {
    var view = xs.mutableSpan
    view.update(repeating: s)
}

func apply(_ body: () -> Void) {
    body()
}

struct Grid {
    var cells: [Int]

    mutating func clearEdges() {
        var span = cells.mutableSpan
        span[0] = 0
        span[span.count - 1] = 0
    }
}

func demo() {
    var xs = [1, 2, 3, 4]
    let before = xs
    var view = xs.mutableSpan
    view[0] = 10
    view.swapAt(1, 3)
    double(&view)
    print(view.count, view.isEmpty, view[1])
    print(xs, before)
    // The array is free again once the span is no longer used.
    xs.append(5)
    print(xs, sum(xs.span))

    var names = ["a" + "b", "c"]
    let copy = names
    fill(&names, with: "z" + "z")
    print(names, copy)

    var points = [Point(x: 1, name: "p"), Point(x: 2, name: "q")]
    var ps = points.mutableSpan
    ps[1].x += 5
    ps[0].name += "!"
    print(points[0].name, points[1].x)

    var fixed: InlineArray<3, Int> = [1, 2, 3]
    let other = fixed
    var fs = fixed.mutableSpan
    fs[2] = 30
    double(&fs)
    print(fixed[0], fixed[2], other[2])

    var grid = Grid(cells: [7, 8, 9])
    grid.clearEdges()
    print(grid.cells)

    do {
        let s = xs.span
        apply { print(s[0], s.count) }
    }
    for round in 0..<3 {
        var again = xs.mutableSpan
        again[round] = -round
    }
    print(xs)

    var none: [Int] = []
    var empty = none.mutableSpan
    empty.update(repeating: 1)
    print(empty.isEmpty)
}

demo()
