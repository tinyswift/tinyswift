enum ParseError: Error {
    case empty
    case negative(Int)
}
struct Label {
    let name: String
    let tags: [String]
    init(_ name: String, count: Int) throws {
        if name.isEmpty {
            throw ParseError.empty
        }
        self.name = name
        if count < 0 {
            throw ParseError.negative(count)
        }
        var t: [String] = []
        for i in 0..<count {
            t.append("\(name)\(i)")
        }
        tags = t
    }
}
for (n, c) in [("a", 2), ("", 1), ("b", -3)] {
    do {
        let l = try Label(n, count: c)
        print(l.name, l.tags)
    } catch ParseError.negative(let k) {
        print("negative", k)
    } catch {
        print("error", error)
    }
}
let maybe = try? Label("z", count: 1)
print(maybe?.tags ?? [])
