// The arguments of `@autoclosure` parameters, as those of `assert`, use `inout`
// parameters and the `self` of mutating methods and initializers.
struct Stack {
    var items = [1, 2, 3]

    mutating func grow() {
        assert(items.count > 2, "small: \(items)")
        items.append(4)
        assert(items.count == 4)
    }
}

struct Half {
    var n: Int
    let twice: Int

    init(_ k: Int) {
        n = k
        twice = k * 2
        assert(n > 0 && twice == k * 2, "bad \(n)")
        n += 1
        assert(n == k + 1)
    }

    mutating func down() -> Int {
        assert(n > 0)
        defer {
            n -= 1
            assert(n >= 0)
        }
        return n
    }
}

func show(_ condition: @autoclosure () -> Bool) {
    print(condition())
}

func isPowerOfTwo(_ n: Int) -> Bool {
    return n & (n - 1) == 0
}

func double(_ numbers: inout [Double]) {
    assert(isPowerOfTwo(numbers.count), "not a power of two")
    for i in 0..<numbers.count {
        numbers[i] *= 2
    }
    show(numbers.count == 2)
}

// The argument may also change the variable.
func takeLast(_ numbers: inout [Int]) {
    show(numbers.removeLast() == 3)
    print(numbers)
    numbers.append(7)
}

func changesOwn() {
    var numbers = [1, 2, 3]
    show(numbers.popLast() == 3 && numbers.popLast() == 2)
    print(numbers)
}

func replace(_ a: inout Int?, _ b: inout Int) {
    b = a ?? b + 1
    show(a == nil && b == 4)
    a = b
}

func mark(_ text: inout String, _ all: inout [String]) {
    assert(text.count > 0 && all.isEmpty)
    text += "!"
    all.append(text)
    assert(all.last == text)
    [1, 2].forEach { _ in show(all.count == 1) }
}

var stack = Stack()
stack.grow()
print(stack.items)
var half = Half(3)
print(half.down(), half.n)
var numbers = [1.5, 2]
double(&numbers)
print(numbers)
var few = [1, 2, 3]
takeLast(&few)
print(few)
changesOwn()
var nothing: Int? = nil
var three = 3
replace(&nothing, &three)
print(nothing ?? 0, three)
var text = "hi"
var all: [String] = []
mark(&text, &all)
print(text, all)
