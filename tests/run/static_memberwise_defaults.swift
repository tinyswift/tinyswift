// A static property whose initial value uses a memberwise initializer
// with inferred field types.
struct Flow {
    var live = true
    var def: [Int] = []
}

enum Flows {
    static let dead = Flow(live: false, def: [])
    static let start = Flow()
}

print(Flows.dead.live, Flows.dead.def.count, Flows.start.live)
