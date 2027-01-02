// Pointers to text, objects, arrays and structs that hold them.

final class Named {
    let name: String

    init(_ name: String) {
        self.name = name
    }

    deinit {
        print("end of", name)
    }
}

func objects() {
    let p = UnsafeMutablePointer<Named>.allocate(capacity: 3)
    p.initialize(to: Named("first"))
    (p + 1).initialize(to: Named("second"))
    do {
        let moved = p.move()
        print("moved", moved.name)
    }
    p[1] = Named("third")
    (p + 1).deinitialize(count: 1)
    print("all gone")
    p.deallocate()
}
objects()

let words = UnsafeMutablePointer<String>.allocate(capacity: 2)
words.initialize(repeating: "x", count: 2)
words[1] = "y"
words.pointee += "z"
words[1].append("!")
print(words.pointee, (words + 1).pointee, words.advanced(by: 1).pointee.count)
let copies = UnsafeMutablePointer<String>.allocate(capacity: 2)
copies.initialize(from: words, count: 2)
print(copies[0], copies[1], copies == words, words + 1 == words.successor(), (words + 1) - words)
copies.deinitialize(count: 2)
copies.deallocate()
words.deinitialize(count: 2)
words.deallocate()

// A list of cells, for types that C knows and for others.
struct Cell<Value> {
    var value: Value
    var next: UnsafeMutablePointer<Cell<Value>>?
}

struct Stack<Value> {
    var head: UnsafeMutablePointer<Cell<Value>>?

    mutating func push(_ x: Value) {
        let cell = UnsafeMutablePointer<Cell<Value>>.allocate(capacity: 1)
        cell.initialize(to: Cell(value: x, next: head))
        head = cell
    }

    mutating func pop() -> Value? {
        guard let cell = head else {
            return nil
        }
        defer {
            cell.deinitialize(count: 1)
            cell.deallocate()
        }
        head = cell.pointee.next
        return cell.pointee.value
    }
}

var numbers = Stack<Int>()
numbers.push(1)
numbers.push(2)
print(numbers.pop()!, numbers.pop()!, numbers.pop() == nil)
var texts = Stack<String>()
texts.push("a")
texts.push("b")
texts.head!.pointee.value += "c"
print(texts.pop()!, texts.pop()!, texts.pop() == nil)

// `&x`, and a pointer that is given on.
func shout(_ p: UnsafeMutablePointer<String>) {
    p.pointee = p.pointee.uppercased()
}

func length(_ p: UnsafePointer<String>) -> Int {
    return p.pointee.count
}

var name = "na"
withUnsafeMutablePointer(to: &name) { p in
    p.pointee += "me"
    print(length(p), length(UnsafePointer(p)))
}
shout(&name)
print(name, length(&name), withUnsafePointer(to: name) { $0.pointee })

// Buffers.
var list = ["b", "a", "c"]
list.withUnsafeMutableBufferPointer { b in
    b.swapAt(0, 1)
    b[0] += "1"
}
print(list, list.withUnsafeBufferPointer { $0.joined() })
let rows = UnsafeMutableBufferPointer<[Int]>.allocate(capacity: 2)
rows.initialize(repeating: [1])
rows[1].append(2)
print(Array(rows), rows.map { $0.count })
rows.deallocate()

// Pointers in text.
let p = UnsafeMutablePointer<Int>.allocate(capacity: 1)
let shown = "<\(p)>"
print(shown.count, shown.hasPrefix("<0x"), shown == "<\(UnsafePointer<Int>(p))>")
p.deallocate()
print(UnsafeRawPointer(bitPattern: 0x1a9f)!)
