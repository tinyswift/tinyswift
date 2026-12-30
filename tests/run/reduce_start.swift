// What `reduce` starts with takes the type that the result needs.
let a: Int = [1.5].reduce(0) { n, _ in n + 1 }
print(a)
let c = [1.5].reduce(0) { n, _ in n + 1 }
print(c)
let xs = [1.5, 2.5]
print(xs.reduce(0) { $0 + $1 * 2 }, xs.reduce(0, +), xs.reduce(0) { $0 + ($1 > 2 ? 1 : 0) }, xs.reduce(0, max))
let d: Double = xs.reduce(0) { n, _ in n + 1 }
let e: Double = [1, 2].reduce(0) { $0 + Double($1) }
let g: Double? = xs.reduce(1) { n, _ in n * 2 }
print(d, e, g ?? 0)
