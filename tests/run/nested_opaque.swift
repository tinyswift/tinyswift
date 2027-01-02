// `some P` inside the types of results and parameters.
protocol Shape { associatedtype U; var area: Double { get }; func unit() -> U }
struct Sq: Shape { let s: Double; var area: Double { s * s }; func unit() -> Int { 1 } }
struct Ci: Shape { let r: Double; var area: Double { .pi * r * r }; func unit() -> String { "u" } }
let shapes: [any Shape] = [Sq(s: 2), Ci(r: 1)]
func describe(_ s: some Shape) -> String { "\(type(of: s)) \(s.area > 3.5) \(s.unit())" }
for s in shapes { print(describe(s)) }
func pair() -> (some Shape, some Shape) { (Sq(s: 1), Ci(r: 2)) }
let (p1, p2) = pair(); print(p1.area, p2.area > 12)
func all() -> [some Shape] { [Sq(s: 1), Sq(s: 2)] }
print(all().map(\.area))
func maybe(_ b: Bool) -> (some Shape)? { b ? Sq(s: 3) : nil }
print(maybe(true)?.area ?? 0, maybe(false) == nil)
func sumAll(_ xs: [some Shape], _ o: (some Shape)?) -> Double { xs.reduce(0) { $0 + $1.area } + (o?.area ?? 0) }
print(sumAll([Sq(s: 1), Sq(s: 2)], Optional<Ci>.none), sumAll([Sq(s: 1)], Sq(s: 3)))
struct Zoo { var two: (first: some Shape, second: some Shape) { (Sq(s: 2), Sq(s: 5)) }
    func find(_ k: Int) -> (some Shape)? { k < 0 ? nil : Sq(s: Double(k)) }
    static func named() -> [String: some Shape] { ["a": Sq(s: 4)] } }
let z = Zoo(); print(z.two.first.area, z.two.second.area, z.find(-1) == nil, z.find(3)!.area, Zoo.named()["a"]!.area)
struct Gen<T: Shape> { let t: T; func both() -> (some Shape, T) { (Sq(s: 1), t) } }
print(Gen(t: Ci(r: 0)).both().1.area)
