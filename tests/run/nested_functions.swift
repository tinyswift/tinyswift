// Nested (local) functions without captures.

func collatzSteps(_ start: Int) -> Int {
    func next(_ n: Int) -> Int {
        return n % 2 == 0 ? n / 2 : 3 * n + 1
    }
    var n = start
    var steps = 0
    while n != 1 {
        n = next(n)
        steps += 1
    }
    return steps
}
print(collatzSteps(27), collatzSteps(1))

func fib(_ n: Int) -> Int {
    func go(_ k: Int, _ a: Int, _ b: Int) -> Int {
        if k == 0 { return a }
        return go(k - 1, b, a + b)
    }
    return go(n, 0, 1)
}
print(fib(50))

let scale = 10
func scaled(_ xs: Int, _ ys: Int) -> Int {
    func area(width w: Int, height h: Int) -> Int { w * h * scale }
    func area(side: Int) -> Int { area(width: side, height: side) }
    return area(width: xs, height: ys) + area(side: 2)
}
print(scaled(3, 4))

struct Matrix {
    var a: Int
    var b: Int
    var c: Int
    var d: Int

    func determinant() -> Int {
        func cross(_ x: Int, _ y: Int, _ z: Int, _ w: Int) -> Int {
            return x * w - y * z
        }
        return cross(a, b, c, d)
    }
}
print(Matrix(a: 3, b: 8, c: 4, d: 6).determinant())

func outer() -> Int {
    func level1() -> Int {
        func level2() -> Int { 2 }
        return level2() * 10
    }
    if true {
        func local() -> Int { 1 }
        return level1() + local()
    }
    return 0
}
print(outer())

// Top-level code can declare functions inside blocks, too.
do {
    func greet(_ name: String) {
        print("hello, \(name)")
    }
    greet("tinyswift")
}
