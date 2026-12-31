// `weak` and `unowned` variables outside of types.
final class Node { let id: Int; init(_ id: Int) { self.id = id }; deinit { print("bye", id) } }
protocol Delegate: AnyObject { func did(_ s: String) }
final class Printer: Delegate { func did(_ s: String) { print("did", s) } }
class Owner { weak var delegate: Delegate?; weak private(set) var node: Node?
    func use(_ n: Node) { node = n; weak var again = n; let show = { print(again?.id ?? -1) }; show(); again = nil; show() } }
func local() {
    weak var w: Node?
    do { let n = Node(1); w = n; withExtendedLifetime(n) { print(w!.id) } }
    print(w == nil)
    let m = Node(2)
    weak var x = m
    print(x?.id ?? 0)
    unowned let u = m
    print(u.id)
    let f = { x?.id }
    print(f() ?? 0)
    withExtendedLifetime(m) {}
}
local()
var strong: Node? = Node(3)
weak var top: Node? = strong
print(top?.id ?? 0)
func look() -> Int { top?.id ?? 0 }
print(look())
strong = nil
print(look(), top == nil)
let kept = Node(4)
weak var again = kept
print(again?.id ?? 0)
let owner = Owner()
var p: Printer? = Printer()
owner.delegate = p
owner.delegate?.did("x")
p = nil
print(owner.delegate == nil)
owner.use(kept)
unowned let sure = kept
print(sure.id, kept.id)
