// `InlineArray<N, Element>`: a fixed number of elements, stored inline
// (Swift 6.2), and `Span`, a read-only view of contiguous elements that
// may not outlive them.

func sum(_ s: Span<Int>) -> Int {
    var total = 0
    for i in s.indices {
        total += s[i]
    }
    return total
}

struct Board {
    var cells: InlineArray<9, Bool> = InlineArray<9, Bool>(repeating: false)

    mutating func mark(_ i: Int) {
        cells[i] = true
    }

    var marked: Int {
        var n = 0
        for i in cells.indices where cells[i] {
            n += 1
        }
        return n
    }
}

func demo() {
    var a: InlineArray<3, Int> = [1, 2, 3]
    a[0] = 10
    print(a.count, a[0], a[2], a.isEmpty)
    // Values: a copy is independent.
    var b = a
    b[1] = 20
    print(a[1], b[1])
    let halves = InlineArray<4, Double>(repeating: 0.5)
    print(halves.count, halves[3])
    let squares = InlineArray<5, Int> { i in i * i }
    print(squares[4], squares.startIndex, squares.endIndex)
    a.swapAt(0, 2)
    print(a[0], a[2])
    let xs = [4, 5, 6]
    print(sum(a.span), sum(xs.span))
    let names = ["ada", "grace"]
    let view = names.span
    print(view.count, view.isEmpty, view[1])
    var board = Board()
    board.mark(4)
    board.mark(0)
    print(board.marked)
}

demo()
