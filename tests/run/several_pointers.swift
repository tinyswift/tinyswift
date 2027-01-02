// Calls that pass several `&x` as C's pointers: in mutating methods,
// initializers, closures and functions with `inout` parameters.

func swapped(_ p: UnsafeMutablePointer<Int32>, _ q: UnsafeMutablePointer<Int32>) {
    (p.pointee, q.pointee) = (q.pointee, p.pointee)
}

func count(_ text: UnsafePointer<CChar>, _ n: UnsafeMutablePointer<Int>) {
    n.pointee += text[0] == 0 ? 0 : 1
}

struct Two {
    var a: Int32
    var b: Int32
    var n = 0

    init() {
        a = 1
        b = 2
        swapped(&a, &b)
    }

    mutating func again() {
        for _ in 0..<3 {
            swapped(&self.a, &b)
            count("x", &n)
        }
    }

    mutating func names(_ xs: [String]) {
        for x in xs {
            count(x, &n)
        }
    }
}

var two = Two()
print(two)
two.again()
two.names(["a", "", "b"])
print(two)

final class Holder {
    var xs: [Int32] = [1, 2]
    var k: Int32 = 7

    func go() {
        swapped(&xs, &k)
    }
}

let holder = Holder()
holder.go()
print(holder.xs, holder.k)

func first(_ xs: inout [Int32], _ n: inout Int) {
    var k: Int32 = 9
    swapped(&xs[0], &k)
    count("first", &n)
}

var list: [Int32] = [1, 3]
var n = 1
first(&list, &n)
print(list, n)

func inClosure() -> [Int32] {
    var a: Int32 = 1
    var b: Int32 = 2
    let f = { swapped(&a, &b) }
    f()
    return [a, b]
}
print(inClosure())

func scaled(_ p: UnsafeMutablePointer<Int32>, _ q: UnsafeMutablePointer<Double>, _ n: Int32) {
    p.pointee *= n
    q.pointee *= Double(n)
}

struct Scale {
    var a: Int32 = 2
    var b = 1.5

    mutating func go() {
        scaled(&a, &b, a)
    }
}

var scale = Scale()
scale.go()
print(scale.a, scale.b)

enum Failure: Error {
    case big
}

func smallest(_ p: UnsafePointer<Int32>) throws -> Int32 {
    if p[0] > 8 {
        throw Failure.big
    }
    return p[0]
}

do {
    print(try smallest(list))
} catch {
    print(error)
}
print((try? smallest([4])) ?? 0)
