enum E { case a, b }
let x: Double? = { let a = 1; return a > 0 ? 2 : nil }()
let y: E = { let a = 1; return a > 0 ? .a : .b }()
let z: E = { .b }()
let w: Double = { 3 }()
let s: (Int) -> Double = { let k = 2; return { Double($0 * k) } }()
print(x ?? 0, y, z, w, s(2))
