struct Inner {
    var tags: [String] = ["a"]
    var count = 1
}
struct P {
    var inner = Inner()
    var tags = ["x", "y"]
    var k = 1
    var names: [String: [Int]] = [:]
    mutating func grow(_ path: WritableKeyPath<P, Int>) {
        raise(&self[keyPath: path])
    }
}
final class Box {
    var tags = ["b"]
    var n = 5
    var p = P()
}
func raise(_ n: inout Int) { n += 1 }
func add<Root>(_ text: String, to root: inout Root, at path: WritableKeyPath<Root, [String]>) {
    root[keyPath: path].append(text)
}
func addObject<Root>(_ text: String, to root: Root, at path: ReferenceWritableKeyPath<Root, [String]>) {
    root[keyPath: path].append(text)
}
func run() {
    var p = P()
    p[keyPath: \.tags].append("!")
    p[keyPath: \.tags[0]].append("?")
    let w = \P.tags
    p[keyPath: w].append("w")
    p[keyPath: w][1] += "+"
    p[keyPath: w].removeFirst()
    raise(&p[keyPath: \.k])
    let k: WritableKeyPath<P, Int> = \.k
    raise(&p[keyPath: k])
    p.grow(\.inner.count)
    p[keyPath: \P.inner].tags.append("in")
    let i = \P.inner
    p[keyPath: i].tags.append("side")
    p[keyPath: i].count += 4
    print(p.tags, p.k, p.inner.tags, p.inner.count)
    add("added", to: &p, at: \.inner.tags)
    print(p.inner.tags)
    let box = Box()
    let r = \Box.tags
    box[keyPath: r].append("c")
    addObject("d", to: box, at: \.tags)
    raise(&box[keyPath: \.n])
    addObject("e", to: box, at: \.p.inner.tags)
    print(box.tags, box.n, box.p.inner.tags)
    var all = [p, P()]
    all[1][keyPath: w].append("second")
    print(all[1].tags)
}
run()
var q = P()
let w = \P.tags
q[keyPath: w].append("top")
raise(&q[keyPath: \.k])
print(q.tags, q.k)
