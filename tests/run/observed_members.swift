// Properties with observers whose values are members of types.

enum Level: Int { case low = 1, high = 9 }

enum Event: Equatable {
    case none
    case key(String)
}

struct Theme {
    static let size = 12
    static let name: String = "dark"
    static let plain = Theme(accent: "gray")
    static let ratio = 1.5
    static let on = true
    var accent: String
}

final class Model {
    var level = Level.low { didSet { print("level", oldValue, level) } }
    var event = Event.key("a") { didSet { print("event", oldValue == .key("a")) } }
    var size = Theme.size { didSet { print("size", oldValue + size) } }
    var name = Theme.name { willSet { print("name", newValue) } }
    var theme = Theme.plain { didSet { print("theme", oldValue.accent, theme.accent) } }
    var ratio = Theme.ratio { didSet { print("ratio", ratio / oldValue) } }
    var on = Theme.on { didSet { print("on", on) } }
    var all = [Level.low] { didSet { print("all", all.count) } }
    var wait = Duration.zero { didSet { print("wait", wait) } }
    lazy var start = Level.high
}

let model = Model()
model.level = .high
model.event = .none
model.size = 3
model.name = "light"
model.theme.accent = "red"
model.ratio *= 2
model.on.toggle()
model.all.append(.high)
model.wait += .seconds(2)
print(model.start)
