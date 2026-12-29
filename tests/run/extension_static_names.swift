// Extensions that add members named as the library's own.
extension Int { init(twice x: Int) { self = x * 2 }; static func random() -> Int { 4 }; static func five() -> Int { 5 } }
extension Bool { static func no() -> Bool { false } }
let a: Int = .init(twice: 4)
let b: Int = .random()
let c: Int = .init(5.5)
let d: Bool = .random() || true
let e: Int = .five()
let f = Int.random(in: 3...3)
let g: Bool = .no()
print(a, b, c, d, e, f, g, Int.random())
