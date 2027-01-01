// `borrowing` and `consuming` methods in extensions, and of types that can be copied.
struct Pool: ~Copyable {
    private var free: [Int]
    let name: String
    init(_ n: Int, _ name: String) { free = Array(0..<n); self.name = name }
    mutating func take() -> Int? { free.popLast() }
    deinit { print("closed", name, free.count) }
}
extension Pool {
    borrowing func count() -> Int { free.count }
    consuming func finish() -> String { "finished \(name) with \(count())" }
}
func use() {
    var p = Pool(3, "p")
    print(p.take() ?? -1, p.count())
    print(p.finish())
    let q = Pool(1, "q")
    print(q.count())
}
use()
struct Point { var x: Int; borrowing func norm() -> Int { x * x } }
extension Point { consuming func moved(by d: Int) -> Point { Point(x: x + d) } }
let a = Point(x: 3)
print(a.norm(), a.moved(by: 1).x, a.x)
enum Way { case up, down; borrowing func sign() -> Int { switch self { case .up: 1; case .down: -1 } } }
print(Way.up.sign() + Way.down.sign())
