// ContinuousClock and Duration: the clock's readings vary, so only their
// order is printed.
let clock = ContinuousClock()
let start = clock.now
var total = 0
for i in 0..<1000 {
    total += i
}
let elapsed = clock.now - start
print(total, elapsed >= .zero, elapsed < .seconds(60))
let measured = clock.measure {
    total += 1
}
print(total, measured >= Duration.zero)
let later: ContinuousClock.Instant = start.advanced(by: .seconds(1))
print(start.duration(to: later), later > start, later - start == .milliseconds(1000))
let a: Duration = .milliseconds(1500)
let b = Duration.seconds(2) + .milliseconds(250)
print(a, b, b - a, a * 3, b / 2)
print(a < b, a == .microseconds(1_500_000), Duration.nanoseconds(500))
let parts = Duration.milliseconds(2500).components
print(parts.seconds, parts.attoseconds, (Duration.zero - .milliseconds(1500)).components)
