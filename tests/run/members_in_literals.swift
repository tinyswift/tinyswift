// `[.left, .right].contains(side)`: what is looked for says what the
// elements are.
enum Side: Equatable { case left, right, top, distance(Int) }
enum Event { case move(Side), stop }
struct Color: Equatable {
    var name: String
    static let red = Color(name: "red")
    static func named(_ name: String) -> Color { Color(name: name) }
}

let side = Side.right
print([.left, .right].contains(side), [.top].contains(side), ![.distance(2)].contains(side))
print([.left, .distance(3)].contains(Side.distance(3)))
print([.red, .named("blue")].firstIndex(of: Color(name: "blue")) ?? -1)
let unknown: Side? = nil
print([.left, .top].contains(unknown))

func shown(_ event: Event) -> String {
    switch event {
    case .move(let s) where [.left, .right].contains(s): "sideways"
    case .move: "elsewhere"
    case .stop: "stopped"
    }
}
print(shown(.move(.left)), shown(.move(.top)), shown(.stop))
let sides: [Side] = [.left, .top, .right, .top]
print(sides.filter { ![.top, .left].contains($0) }.count)
