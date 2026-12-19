// Recursive and iterative Fibonacci.
func fib(_ n: Int) -> Int {
    if n < 2 {
        return n
    }
    return fib(n - 1) + fib(n - 2)
}

func fibIter(upTo n: Int) -> Int {
    var a = 0
    var b = 1
    for _ in 0..<n {
        let next = a + b
        a = b
        b = next
    }
    return a
}

for i in 0...10 {
    print("fib(\(i)) = \(fib(i))")
}
print(fibIter(upTo: 90))
