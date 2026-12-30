// swift-flags: -parse-as-library
func load(_ n: Int) async -> Int {
    await Task.yield()
    return n * 2
}
struct Bad: Error {}
struct S {
    let a: Int
    let b: String
    init(_ n: Int) async {
        a = await load(n)
        b = "s\(a)"
    }
    init(checked n: Int) async throws {
        if n < 0 { throw Bad() }
        await self.init(n)
    }
}
class C {
    var x: Int
    init(x: Int) async { self.x = await load(x) }
    convenience init() async { await self.init(x: 5) }
}
class D: C {
    var y = 1
    override init(x: Int) async {
        y = 3
        await super.init(x: x)
        y += self.x
    }
}
actor A {
    var n: Int
    init(n: Int) async { self.n = await load(n) }
}
struct F {
    let n: Int
    init?(_ n: Int) async {
        if n < 0 { return nil }
        self.n = await load(n)
    }
    init?(twice n: Int) async throws {
        if n == 0 { throw Bad() }
        await self.init(n * 2)
    }
}
protocol Made { init(_ n: Int) async }
struct G<T>: Made {
    let items: [T]
    init(_ n: Int) async {
        items = []
        _ = await load(n)
    }
    init(of x: T) async {
        items = [x, x]
        await Task.yield()
    }
}
enum E: Made {
    case small, big
    init(_ n: Int) async { self = await load(n) > 9 ? .big : .small }
}
func make<M: Made>(_ t: M.Type, _ n: Int) async -> M { await M(n) }
@main
struct Main {
    static func main() async {
        let s = await S(4)
        print(s.a, s.b)
        do {
            _ = try await S(checked: -1)
        } catch {
            print("bad")
        }
        print(try! await S(checked: 1).a)
        print(await C().x, await D(x: 2).y)
        async let c = S(9)
        print(await c.b)
        let a = await A(n: 3)
        print(await a.n)
        let f = await F(3)
        print(f?.n ?? 0, await F(-1) == nil)
        do {
            print(try await F(twice: -1) == nil, try await F(twice: 1)!.n)
            _ = try await F(twice: 0)
        } catch {
            print("caught")
        }
        print(await G(of: "x").items, await G<Int>(1).items.count)
        print(await make(E.self, 5), await make(E.self, 4))
    }
}
