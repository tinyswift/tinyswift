// Pointers to values that can't be copied.

struct File: ~Copyable {
    var number: Int
    func show() { print("file \(number)") }
    mutating func reopen() { number += 100 }
    deinit { print("close \(number)") }
}

enum Job: ~Copyable {
    case idle
    case open(File)
}

// A value kept outside of the struct that owns it.
struct Box<Wrapped: ~Copyable>: ~Copyable {
    private let pointer: UnsafeMutablePointer<Wrapped>

    init(_ value: consuming Wrapped) {
        pointer = UnsafeMutablePointer<Wrapped>.allocate(capacity: 1)
        pointer.initialize(to: value)
    }

    consuming func take() -> Wrapped {
        let value = pointer.move()
        pointer.deallocate()
        discardPointer()
        return value
    }

    private func discardPointer() {}
}

// A list that owns its items.
struct Stack<Item: ~Copyable>: ~Copyable {
    private var memory: UnsafeMutablePointer<Item>
    private var capacity = 2
    private(set) var count = 0

    init() {
        memory = .allocate(capacity: 2)
    }

    mutating func push(_ item: consuming Item) {
        if count == capacity {
            let bigger = UnsafeMutablePointer<Item>.allocate(capacity: capacity * 2)
            bigger.moveInitialize(from: memory, count: count)
            memory.deallocate()
            memory = bigger
            capacity *= 2
        }
        (memory + count).initialize(to: item)
        count += 1
    }

    mutating func pop() -> Item? {
        if count == 0 { return nil }
        count -= 1
        return (memory + count).move()
    }

    func look(_ body: (borrowing Item) -> Void) {
        for i in 0..<count { body(memory[i]) }
    }

    deinit {
        memory.deinitialize(count: count)
        memory.deallocate()
    }
}

func rename(_ f: inout File) { f.number *= 2 }
func see(_ f: borrowing File) { print("see \(f.number)") }

func pointers() {
    let p = UnsafeMutablePointer<File>.allocate(capacity: 2)
    p.initialize(to: File(number: 1))
    p.advanced(by: 1).initialize(to: File(number: 2))
    p.pointee.show()
    p[1].reopen()
    p[1].show()
    p.pointee.number = 7
    rename(&p.pointee)
    see(p.pointee)
    see(p[1])
    p.pointee = File(number: 3)
    print(p == p + 1, p < p + 1, (p + 1) - p)
    let first = p.move()
    first.show()
    (p + 1).deinitialize(count: 1)
    p.deallocate()
    print("freed")
}
pointers()

func boxes() {
    let box = Box(File(number: 20))
    let file = box.take()
    file.show()
}
boxes()

func jobs() {
    let p = UnsafeMutablePointer<Job>.allocate(capacity: 1)
    p.initialize(to: .open(File(number: 30)))
    switch p.move() {
    case .idle: print("idle")
    case .open(let f): f.show()
    }
    p.initialize(to: .idle)
    p.deinitialize(count: 1)
    p.deallocate()
}
jobs()

func stacks() {
    var stack = Stack<File>()
    for n in 40..<45 { stack.push(File(number: n)) }
    stack.look { print("item \($0.number)") }
    if let last = stack.pop() { last.show() }
    print(stack.count)
}
stacks()
