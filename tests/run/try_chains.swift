// `try` with optional chains and with calls that give nothing back.
struct Broken: Error {
    let n: Int
}

final class Node {
    let value: Int
    var next: Node?

    init(_ value: Int, _ next: Node?) {
        self.value = value
        self.next = next
    }

    func check() throws {
        if value > 2 {
            throw Broken(n: value)
        }
        print("checked", value)
    }

    func double() throws -> Int {
        if value > 2 {
            throw Broken(n: value)
        }
        return value * 2
    }

    func following() throws -> Node? {
        return next
    }
}

func walk(_ n: Node?) throws -> Int {
    try n?.check()
    let d = try n?.double()
    let e = try n?.following()?.double()
    try n?.next?.next?.check()
    return (d ?? 0) + (e ?? 0)
}

func quick(_ n: Node?) -> Int {
    try! n?.check()
    try? n?.next?.check()
    return (try? n?.next?.double()) ?? -1
}

func each(_ op: (() throws -> Void)?) rethrows {
    try op?()
}

func run() {
    do {
        print(try walk(nil), try walk(Node(1, nil)), try walk(Node(1, Node(2, nil))))
        print(try walk(Node(1, Node(2, Node(3, nil)))))
    } catch let b as Broken {
        print("broken", b.n)
    } catch {}
    print(quick(nil), quick(Node(1, Node(2, nil))), quick(Node(1, Node(3, nil))))
    each { print("hi") }
    each(nil)
    do {
        try each { throw Broken(n: 9) }
    } catch {
        print("each failed")
    }
}

run()
