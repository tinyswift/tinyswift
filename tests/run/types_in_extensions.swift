// Types declared in extensions of the library's generic types.

extension Array {
    struct Chunk {
        let items: [Element]
        let index: Int

        var first: Element? {
            return items.first
        }
    }

    struct Chunks {
        let size: Int
        var all: [Chunk] = []

        init(_ base: [Element], size: Int) {
            self.size = size
            var at = 0
            while at < base.count {
                let end = Swift.min(at + size, base.count)
                all.append(Chunk(items: Array(base[at..<end]), index: at / size))
                at = end
            }
        }
    }

    enum Side {
        case left, right
    }

    func chunks(of size: Int) -> Chunks {
        return Chunks(self, size: size)
    }

    func end(_ side: Side) -> Element? {
        switch side {
        case .left: return first
        case .right: return last
        }
    }
}

extension Dictionary {
    struct Entry {
        var key: Key
        var value: Value
    }

    func entry(_ key: Key) -> Entry? {
        guard let value = self[key] else {
            return nil
        }
        return Entry(key: key, value: value)
    }
}

extension Optional {
    fileprivate final class Box {
        let value: Wrapped?

        init(_ value: Wrapped?) {
            self.value = value
        }
    }

    func boxed() -> String {
        let box = Box(self)
        return box.value == nil ? "empty" : "full"
    }
}

extension Array where Element: Comparable {
    private struct Largest {
        var best: Element?

        mutating func see(_ e: Element) {
            if let b = best, b >= e {
                return
            }
            best = e
        }
    }

    func largest() -> Element? {
        var l = Largest()
        for e in self {
            l.see(e)
        }
        return l.best
    }
}

for chunk in [1, 2, 3, 4, 5].chunks(of: 2).all {
    print(chunk.index, chunk.items, chunk.first ?? 0)
}
print(["a", "b", "c"].chunks(of: 2).all.map { $0.items.joined(separator: "+") })
print([4, 5, 6].end(.left) ?? 0, [4, 5, 6].end(.right) ?? 0)
if var e = ["one": 1].entry("one") {
    e.value += 1
    print(e.key, e.value)
}
print(["one": 1].entry("two") == nil)
print(Int?.none.boxed(), Optional("x").boxed())
print([3, 9, 2].largest() ?? 0, ["b", "c", "a"].largest() ?? "")
