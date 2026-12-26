// Appending to an array or string that is shared again before every append
// copies it each time, but must not grow it each time: 100 doublings of the
// capacity would need more memory than there is.

struct Log {
    var lines: [Int] = []
    var text = ""

    mutating func add(_ n: Int) -> Int {
        let before = lines
        let old = text
        lines.append(n)
        text += "x"
        return before.count + old.count
    }
}

var log = Log()
var total = 0
for i in 0..<100 {
    total += log.add(i)
}
print(log.lines.count, log.text.count, total)
print(log.lines[99], log.lines.reduce(0, +))
