// Pointers to structs of C scalars, laid out as C lays them out.
struct Point {
    var x: Int32
    var y: Int32
}

struct Particle {
    var id: UInt8
    var pos: Point
    var mass: Double
    var alive: Bool
}

let ps = UnsafeMutablePointer<Particle>.allocate(capacity: 3)
ps.initialize(repeating: Particle(id: 0, pos: Point(x: 0, y: 0), mass: 1.0, alive: true), count: 3)
for i in 0..<3 {
    ps[i].id = UInt8(i + 1)
    ps[i].pos.x = Int32(i * 10)
    ps[i].pos.y = -Int32(i)
    ps[i].mass *= Double(i) + 0.5
}
ps[1].alive = false
var total = 0.0
for i in 0..<3 {
    let p = ps[i]
    print(p.id, p.pos.x, p.pos.y, p.mass, p.alive)
    total += ps[i].mass
}
print(total)
let second = ps + 1
print(second.pointee.pos.x, ps.advanced(by: 2).pointee.id)
second.pointee = Particle(id: 9, pos: Point(x: 7, y: 8), mass: 2.5, alive: true)
print(ps[1].id, ps[1].pos.y, ps[1].alive)
let one = UnsafeMutablePointer<Point>.allocate(capacity: 1)
one.initialize(to: Point(x: 3, y: 4))
let view = UnsafePointer(one)
print(view.pointee.x * view.pointee.y)
one.deallocate()
ps.deallocate()
