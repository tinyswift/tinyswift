// expect-trap: Fatal error: overlapping accesses to 'numbers', but modification requires exclusive access
// Without the check, `slot` would point into an array that is gone.
var numbers = [1, 2, 3]

func grow() {
    for i in 0..<100 {
        numbers.append(i)
    }
}

func set(_ slot: inout Int, _ growFirst: Bool) {
    if growFirst {
        grow()
    }
    slot = 42
}

set(&numbers[0], false)
print(numbers)
set(&numbers[0], true)
print("unreachable")
