// Several patterns in one `catch`, and static variables that start as `nil`.
enum Failure: Error {
    case missing, broken(Int), late(Int), other
}
struct Plain: Error {}

func describe(_ error: any Error) -> String {
    do {
        throw error
    } catch Failure.missing, is Plain {
        return "missing or plain"
    } catch Failure.broken(let n), Failure.late(let n) where n > 1 {
        let twice = { n * 2 }
        return "broken or late \(twice())"
    } catch {
        return "something else"
    }
}
print(describe(Failure.missing), describe(Plain()), separator: ", ")
print(describe(Failure.broken(1)), describe(Failure.late(1)), describe(Failure.late(3)), separator: ", ")
print(describe(Failure.other))

struct Settings {
    static var last: Int?
    static var name: String!
}
print(Settings.last as Any)
Settings.last = 4
Settings.name = "set"
print(Settings.last ?? 0, Settings.name.count)
