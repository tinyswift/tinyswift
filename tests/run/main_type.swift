// swift-flags: -parse-as-library
// The program starts at the `main` of the type marked `@main`.
let greeting = "hello"
protocol Command {
    init()
    func run() async throws -> Int
}
extension Command {
    static func main() async throws {
        print(greeting, try await Self().run())
    }
}
struct Other {
    static func main() { print("no") }
}
@main
struct Tool: Command {
    let limit = 3
    func run() async throws -> Int {
        let sum = Task { (1...limit).reduce(0, +) }
        return await sum.value
    }
}
