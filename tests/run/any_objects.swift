// Values of class types as `any P` and `AnyObject`: `weak`, `===` and changes.
protocol Delegate: AnyObject { func done(_ n: Int); var count: Int { get set } }
final class A: Delegate {
    var count = 0
    func done(_ n: Int) { count += n; print("done", n) }
    deinit { print("bye") }
}
class Worker {
    weak var delegate: Delegate?
    weak var other: AnyObject?
    var x: Int
    init(_ d: (any Delegate)?) { delegate = d; x = 1 }
    func run() { delegate?.done(x); delegate?.count += 5; if let d = delegate { print(d.count) } }
}
var a: A? = A()
let w = Worker(a)
w.run()
w.other = a
print(w.other === a, w.delegate === w.other, w.delegate == nil, w.other !== w)
a = nil
w.run()
print(w.delegate == nil, w.other == nil, w.other === a)
let b = A()
w.delegate = b
w.delegate?.done(3)
w.delegate = nil
w.run()
let xs: [AnyObject] = [w, b]
for x in xs { if x is A { print("A") } else if let k = x as? Worker { print("W", k.x) } }
print(xs[0] === w, xs[1] === w, xs.contains { $0 === b })
