class Counter {
    func step(_ x: inout Int, _ log: inout [String]) -> Int {
        x += 1
        log.append("counter")
        return x
    }
}
class Jump: Counter {
    override func step(_ x: inout Int, _ log: inout [String]) -> Int {
        _ = super.step(&x, &log)
        x += 10
        log.append("jump")
        return -x
    }
}
func run(_ c: Counter) {
    var n = 0
    var log: [String] = []
    let r = c.step(&n, &log)
    print(n, r, log)
}
run(Counter())
run(Jump())
