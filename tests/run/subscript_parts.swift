// Changing a part of what a type's own subscript returns: the element is
// read once, changed and written back once.
struct Cell {
    var n: Int
    var tags: [String] = []
    var pair = (1, 2)
}

struct Grid {
    var cells: [Cell]
    let width: Int

    subscript(row: Int, column: Int) -> Cell {
        get {
            print("get", row, column)
            return cells[row * width + column]
        }
        set {
            print("set", row, column)
            cells[row * width + column] = newValue
        }
    }
}

struct Counts {
    var n = [0, 0, 0]

    subscript(i: Int) -> Int {
        get { return n[i] }
        set { n[i] = newValue }
    }
}

var calls = 0

func next() -> Int {
    calls += 1
    return calls
}

func demo() {
    var g = Grid(cells: [Cell(n: 1), Cell(n: 2), Cell(n: 3), Cell(n: 4)], width: 2)
    g[0, 1].n = 20
    g[1, 0].n += 5
    g[1, 1].tags += ["x"]
    g[1, 1].pair.1 = next()
    g[next() - 2, 0].n = 7
    print(g.cells[0].n, g.cells[1].n, g.cells[2].n, g.cells[3].tags, g.cells[3].pair.1)
    var c = Counts()
    c[next() - 3] += 10
    c[1] += next()
    print(c.n, calls)
}

demo()
