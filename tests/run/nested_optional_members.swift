// `.member` where a `T??` is expected.
enum Flavor { case plain, none, mixed(Int) }
struct Point {
    var x = 0
    static let origin = Point()
    static func at(_ x: Int) -> Point { Point(x: x) }
}
let a: Flavor? = .plain
let b: Flavor?? = .plain
let c: Flavor?? = .mixed(1)
let n: Flavor? = .none
print(a!, b!!, c!!, n == nil)
let p: Point?? = .at(3)
let q: Point?? = .origin
let m: Int?? = .max
print(p!!.x, q!!.x, m!! == Int.max)
