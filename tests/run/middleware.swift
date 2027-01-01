// Requests through layers of middleware, routes, streams and groups of tasks.
import Foundation
protocol Middleware { func handle(_ r: Request, next: (Request) async throws -> Response) async throws -> Response }
struct Request { var path: String; var headers: [String: String] = [:]; var body = Data() }
struct Response: CustomStringConvertible { var status = 200; var body = ""; var description: String { "\(status) \(body)" } }
struct Logger: Middleware { let log: Log; func handle(_ r: Request, next: (Request) async throws -> Response) async throws -> Response { await log.add("> \(r.path)"); let out = try await next(r); await log.add("< \(out.status)"); return out } }
actor Log { var lines: [String] = []; func add(_ s: String) { lines.append(s) } }
struct Auth: Middleware { var token: String; func handle(_ r: Request, next: (Request) async throws -> Response) async throws -> Response { guard r.headers["auth"] == token else { return Response(status: 401) }; return try await next(r) } }
enum RouteError: Error { case notFound(String) }
final class Router: @unchecked Sendable {
    typealias Handler = @Sendable (Request, [String: Substring]) async throws -> Response
    private var routes: [(pattern: [Substring], handler: Handler)] = []
    private var stack: [any Middleware] = []
    @discardableResult func use(_ m: any Middleware) -> Self { stack.append(m); return self }
    func on(_ pattern: String, _ h: @escaping Handler) { routes.append((pattern.split(separator: "/"), h)) }
    private func match(_ pattern: [Substring], _ path: [Substring]) -> [String: Substring]? {
        guard pattern.count == path.count else { return nil }
        var out: [String: Substring] = [:]
        for (p, s) in zip(pattern, path) { if p.first == ":" { out[String(p.dropFirst())] = s } else if p != s { return nil } }
        return out
    }
    func dispatch(_ r: Request) async -> Response {
        let end: (Request) async throws -> Response = { r in
            let parts = r.path.split(separator: "/")
            for (pattern, handler) in self.routes { if let args = self.match(pattern, parts) { return try await handler(r, args) } }
            throw RouteError.notFound(r.path)
        }
        let chain = stack.reversed().reduce(end) { next, m in { r in try await m.handle(r, next: next) } }
        do { return try await chain(r) } catch RouteError.notFound(let p) { return Response(status: 404, body: p) } catch { return Response(status: 500, body: "\(error)") }
    }
}
let log = Log(); let router = Router().use(Logger(log: log)).use(Auth(token: "s3"))
router.on("/users/:id") { _, args in Response(body: "user \(args["id"]!)") }
router.on("/sum/:a/:b") { _, args in
    guard let a = args["a"].flatMap({ Int($0) }), let b = args["b"].flatMap({ Int($0) }) else { throw CancellationError() }
    return Response(body: String(a + b))
}
for path in ["/users/7", "/sum/2/40", "/nope"] { print(await router.dispatch(Request(path: path, headers: ["auth": "s3"]))) }
print(await router.dispatch(Request(path: "/users/1")), await log.lines)
let start = ContinuousClock.now; try await Task.sleep(for: .milliseconds(5)); print(start.duration(to: .now) >= .milliseconds(5))
let results = try await withThrowingTaskGroup(of: (Int, String).self) { g in for i in 0..<3 { g.addTask { (i, "r\(i)") } }; return try await g.reduce(into: [Int: String]()) { $0[$1.0] = $1.1 } }
print(results.sorted { $0.key < $1.key }.map(\.value))
let (stream, cont) = AsyncStream.makeStream(of: Int.self); Task { for i in 0..<3 { cont.yield(i) }; cont.finish() }
var got: [Int] = []; for await x in stream.filter({ $0 != 1 }) { got.append(x) }; print(got)
let t = Task { () -> Int in try Task.checkCancellation(); return 5 }; print(try await t.value, await t.result)
