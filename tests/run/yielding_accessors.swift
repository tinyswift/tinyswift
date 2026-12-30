// `_read` and `_modify`: accessors that yield a place.
struct Matrix {
    var items: [Double]
    let width: Int
    var log: [String] = []
    subscript(r: Int, c: Int) -> Double {
        _read { yield items[r * width + c] }
        _modify {
            precondition(c < width)
            yield &items[r * width + c]
        }
    }
    var first: Double {
        _read {
            yield items[0]
        }
        _modify {
            defer { log.append("changed") }
            yield &items[0]
        }
    }
    var last: Double {
        get { items[items.count - 1] }
        _modify {
            var copy = items[items.count - 1]
            yield &copy
            items[items.count - 1] = copy * 10
        }
    }
    var some: Double? {
        _read {
            if items.isEmpty { yield nil } else { yield items[0] }
        }
    }
}
var m = Matrix(items: [1, 2, 3, 4], width: 2)
m[1, 0] += 5
m[0, 1] = 7
m.first += 1
m.last -= 1
print(m[1, 0], m.items, m.first, m.last, m.log, m.some!)

final class Box<T> {
    private var stored: T
    init(_ x: T) { stored = x }
    var value: T {
        _read { yield stored }
        _modify { yield &stored }
    }
}
let box = Box([1, 2])
box.value.append(3)
box.value[0] = 9
func change(_ xs: inout [Int]) { xs.removeLast() }
change(&box.value)
print(box.value, box.value.count)
var yield = 1
yield += 1
print(yield)
