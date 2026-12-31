// A closure after a call is for the last parameter: those before it that take
// no function get their defaults.
enum Style {
    case plain, bold
    case sized(Int)
}
struct Options: OptionSet {
    let rawValue: Int
    static let loud = Options(rawValue: 1)
}
struct Settings {
    var depth = 2
}
func named<R>(_ label: StaticString = #function, _ body: () -> R) -> R {
    print("in", label)
    return body()
}
func styled(_ style: Style = .plain, _ body: () -> Int) -> Int {
    if case .sized(let n) = style {
        return body() * n
    }
    return body()
}
func sized(_ style: Style = .sized(3), _ settings: Settings = Settings(), _ options: Options = [], _ body: () -> Int) -> Int {
    styled(style, body) + settings.depth + options.rawValue
}
func handled(_ first: () -> Int = { 1 }, _ second: () -> Int = { 2 }) -> Int { first() * 10 + second() }
struct Box {
    func open(_ style: Style = .bold, _ body: (Int) -> String) -> String { body(7) + "\(style)" }
}
func caller() -> Int { named { 4 } }
print(caller(), named("top") { "text" })
print(styled { 5 }, styled(.sized(2)) { 5 })
print(sized { 6 }, sized(.plain) { 6 }, sized(.plain, Settings(depth: 0), .loud) { 6 })
print(Box().open { "n\($0) " })
print(handled(), handled({ 3 }, { 4 }))
