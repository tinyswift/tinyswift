struct P { var tags = ["x"]; var k = 1 }
final class Box { var n = [1] }
func raise(_ n: inout Int) { n += 1 }
var calls = 0
func next() -> Int { calls += 1; return calls - 1 }
let w = \P.tags
func paths() -> [WritableKeyPath<P, [String]>] { calls += 10; return [w] }
var shared = P()
func tag() -> String { shared.tags.append("first"); return "second" }
let box = Box()
func getBox() -> Box { calls += 100; return box }
func run() {
    var all = [P(), P()]
    all[next()][keyPath: w].append("a")
    all[next()][keyPath: paths()[0]].append("b")
    print(all[0].tags, all[1].tags, calls)
    let n = \Box.n
    getBox()[keyPath: n].append(2)
    print(box.n, calls)
    let last = all[1][keyPath: w].removeLast()
    print(last, all[1].tags)
    shared[keyPath: w].append(tag())
    print(shared.tags)
    if all[0][keyPath: w].popLast() != nil { print(all[0].tags) }
}
run()
var q = P()
q[keyPath: w].append("1")
q[keyPath: w].append("2")
q[keyPath: paths()[0]].append("3")
q[keyPath: paths()[0]].append("4")
let gone = q[keyPath: w].removeFirst()
for i in 5...6 { q[keyPath: w].append(String(i)) }
print(q.tags, gone, calls)
