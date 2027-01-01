// Pointers to what C has no layout for, as `UnsafeMutablePointer<String>`
// (see `slots.rs`): a place among those that an object keeps.
final class __SlotMemory<T> {
    var slots: [T?]
    init(_ count: Int) {
        slots = Array(repeating: nil, count: count)
    }
    func read(_ i: Int) -> T {
        precondition(i >= 0 && i < slots.count, "Pointer out of the memory it was made for")
        guard let x = slots[i] else {
            fatalError("Memory is read before it is initialized")
        }
        return x
    }
    func write(_ i: Int, _ x: T?) {
        precondition(i >= 0 && i < slots.count, "Pointer out of the memory it was made for")
        slots[i] = x
    }
    func move(_ from: __SlotMemory<T>, _ source: Int, _ i: Int, _ count: Int, _ emptied: Bool) {
        var moved: [T?] = []
        for k in 0..<count {
            moved.append(from.read(source + k))
            if emptied {
                from.write(source + k, nil)
            }
        }
        for k in 0..<count {
            write(i + k, moved[k])
        }
    }
}
struct __Slots<Pointee>: Hashable, Comparable, CustomDebugStringConvertible {
    typealias Stride = Int
    let __memory: __SlotMemory<Pointee>
    let __at: Int
    init(__memory: __SlotMemory<Pointee>, __at: Int) {
        self.__memory = __memory
        self.__at = __at
    }
    init(__of p: __MutableSlots<Pointee>) {
        __memory = p.__memory
        __at = p.__at
    }
    init(_ p: __Slots<Pointee>) {
        self = p
    }
    var pointee: Pointee { __memory.read(__at) }
    subscript(i: Int) -> Pointee { __memory.read(__at + i) }
    func advanced(by n: Int) -> __Slots<Pointee> {
        return __Slots(__memory: __memory, __at: __at + n)
    }
    func distance(to other: __Slots<Pointee>) -> Int {
        return other.__at - __at
    }
    func successor() -> __Slots<Pointee> {
        return advanced(by: 1)
    }
    func predecessor() -> __Slots<Pointee> {
        return advanced(by: -1)
    }
    func deallocate() {
        __memory.slots = []
    }
    func hash(into hasher: inout Hasher) {
        hasher.combine(__at)
    }
    var debugDescription: String { "0x0000000000000000" }
    static func == (a: __Slots<Pointee>, b: __Slots<Pointee>) -> Bool {
        return a.__memory === b.__memory && a.__at == b.__at
    }
    static func < (a: __Slots<Pointee>, b: __Slots<Pointee>) -> Bool {
        return a.__at < b.__at
    }
    static func + (p: __Slots<Pointee>, n: Int) -> __Slots<Pointee> {
        return p.advanced(by: n)
    }
    static func - (p: __Slots<Pointee>, n: Int) -> __Slots<Pointee> {
        return p.advanced(by: -n)
    }
    static func - (p: __Slots<Pointee>, q: __Slots<Pointee>) -> Int {
        return p.__at - q.__at
    }
    static func += (p: inout __Slots<Pointee>, n: Int) {
        p = p.advanced(by: n)
    }
    static func -= (p: inout __Slots<Pointee>, n: Int) {
        p = p.advanced(by: -n)
    }
}
struct __MutableSlots<Pointee>: Hashable, Comparable, CustomDebugStringConvertible {
    typealias Stride = Int
    let __memory: __SlotMemory<Pointee>
    let __at: Int
    init(__memory: __SlotMemory<Pointee>, __at: Int) {
        self.__memory = __memory
        self.__at = __at
    }
    init(mutating p: __Slots<Pointee>) {
        __memory = p.__memory
        __at = p.__at
    }
    init(_ p: __MutableSlots<Pointee>) {
        self = p
    }
    static func allocate(capacity: Int) -> __MutableSlots<Pointee> {
        return __MutableSlots(__memory: __SlotMemory(capacity), __at: 0)
    }
    var pointee: Pointee {
        get { __memory.read(__at) }
        nonmutating set { __memory.write(__at, newValue) }
    }
    subscript(i: Int) -> Pointee {
        get { __memory.read(__at + i) }
        nonmutating set { __memory.write(__at + i, newValue) }
    }
    func initialize(to value: Pointee) {
        __memory.write(__at, value)
    }
    func initialize(repeating value: Pointee, count: Int) {
        for i in 0..<count {
            __memory.write(__at + i, value)
        }
    }
    func initialize(from source: __Slots<Pointee>, count: Int) {
        __memory.move(source.__memory, source.__at, __at, count, false)
    }
    func initialize(from source: __MutableSlots<Pointee>, count: Int) {
        __memory.move(source.__memory, source.__at, __at, count, false)
    }
    func initialize(from source: [Pointee], count: Int) {
        for i in 0..<count {
            __memory.write(__at + i, source[i])
        }
    }
    func update(repeating value: Pointee, count: Int) {
        initialize(repeating: value, count: count)
    }
    func update(from source: __Slots<Pointee>, count: Int) {
        initialize(from: source, count: count)
    }
    func update(from source: __MutableSlots<Pointee>, count: Int) {
        initialize(from: source, count: count)
    }
    func assign(repeating value: Pointee, count: Int) {
        initialize(repeating: value, count: count)
    }
    func assign(from source: __Slots<Pointee>, count: Int) {
        initialize(from: source, count: count)
    }
    func assign(from source: __MutableSlots<Pointee>, count: Int) {
        initialize(from: source, count: count)
    }
    func moveInitialize(from source: __MutableSlots<Pointee>, count: Int) {
        __memory.move(source.__memory, source.__at, __at, count, true)
    }
    func moveUpdate(from source: __MutableSlots<Pointee>, count: Int) {
        __memory.move(source.__memory, source.__at, __at, count, true)
    }
    func move() -> Pointee {
        let x = __memory.read(__at)
        __memory.write(__at, nil)
        return x
    }
    @discardableResult
    func deinitialize(count: Int) -> UnsafeMutableRawPointer? {
        for i in 0..<count {
            __memory.write(__at + i, nil)
        }
        return nil
    }
    func advanced(by n: Int) -> __MutableSlots<Pointee> {
        return __MutableSlots(__memory: __memory, __at: __at + n)
    }
    func distance(to other: __MutableSlots<Pointee>) -> Int {
        return other.__at - __at
    }
    func successor() -> __MutableSlots<Pointee> {
        return advanced(by: 1)
    }
    func predecessor() -> __MutableSlots<Pointee> {
        return advanced(by: -1)
    }
    func deallocate() {
        __memory.slots = []
    }
    func hash(into hasher: inout Hasher) {
        hasher.combine(__at)
    }
    var debugDescription: String { "0x0000000000000000" }
    static func == (a: __MutableSlots<Pointee>, b: __MutableSlots<Pointee>) -> Bool {
        return a.__memory === b.__memory && a.__at == b.__at
    }
    static func < (a: __MutableSlots<Pointee>, b: __MutableSlots<Pointee>) -> Bool {
        return a.__at < b.__at
    }
    static func + (p: __MutableSlots<Pointee>, n: Int) -> __MutableSlots<Pointee> {
        return p.advanced(by: n)
    }
    static func - (p: __MutableSlots<Pointee>, n: Int) -> __MutableSlots<Pointee> {
        return p.advanced(by: -n)
    }
    static func - (p: __MutableSlots<Pointee>, q: __MutableSlots<Pointee>) -> Int {
        return p.__at - q.__at
    }
    static func += (p: inout __MutableSlots<Pointee>, n: Int) {
        p = p.advanced(by: n)
    }
    static func -= (p: inout __MutableSlots<Pointee>, n: Int) {
        p = p.advanced(by: -n)
    }
}
// (For `debugDescription` only.)
func __tsSlotsAddress<T>(_ p: __Slots<T>) -> UnsafeMutableRawPointer {
    return __tsRawFromBits(4096 + p.__at * 8)
}
func __tsMutableSlotsAddress<T>(_ p: __MutableSlots<T>) -> UnsafeMutableRawPointer {
    return __tsSlotsAddress(__Slots(__of: p))
}
// A pointer to what can't be copied: each place is a box of its own, whose
// value `p.pointee` and `p[i]` name (see `owned_place`).
final class __OwnedSlot<T: ~Copyable> {
    var value: T?
    init() {
        value = nil
    }
    func fill(_ x: consuming T) {
        value = consume x
    }
    func take() -> T {
        guard let x = __tsTake(&value) else {
            fatalError("Memory is read before it is initialized")
        }
        return x
    }
    func drop() {
        value = nil
    }
}
final class __OwnedSlotMemory<T: ~Copyable> {
    var slots: [__OwnedSlot<T>] = []
    init(_ count: Int) {
        for _ in 0..<count {
            slots.append(__OwnedSlot<T>())
        }
    }
}
struct __OwnedSlots<Pointee: ~Copyable>: Hashable, Comparable, CustomDebugStringConvertible {
    typealias Stride = Int
    let __memory: __OwnedSlotMemory<Pointee>
    let __at: Int
    init(__memory: __OwnedSlotMemory<Pointee>, __at: Int) {
        self.__memory = __memory
        self.__at = __at
    }
    init(_ p: __OwnedSlots<Pointee>) {
        self = p
    }
    init(mutating p: __OwnedSlots<Pointee>) {
        self = p
    }
    static func allocate(capacity: Int) -> __OwnedSlots<Pointee> {
        return __OwnedSlots(__memory: __OwnedSlotMemory<Pointee>(capacity), __at: 0)
    }
    func __slot(_ i: Int) -> __OwnedSlot<Pointee> {
        let k = __at + i
        precondition(k >= 0 && k < __memory.slots.count, "Pointer out of the memory it was made for")
        return __memory.slots[k]
    }
    func initialize(to value: consuming Pointee) {
        __slot(0).fill(consume value)
    }
    func move() -> Pointee {
        return __slot(0).take()
    }
    func moveInitialize(from source: __OwnedSlots<Pointee>, count: Int) {
        let forward = source.__at > __at
        for k in 0..<count {
            let i = forward ? k : count - 1 - k
            __slot(i).fill(source.__slot(i).take())
        }
    }
    func moveUpdate(from source: __OwnedSlots<Pointee>, count: Int) {
        moveInitialize(from: source, count: count)
    }
    @discardableResult
    func deinitialize(count: Int) -> UnsafeMutableRawPointer? {
        for i in 0..<count {
            __slot(i).drop()
        }
        return nil
    }
    func advanced(by n: Int) -> __OwnedSlots<Pointee> {
        return __OwnedSlots(__memory: __memory, __at: __at + n)
    }
    func distance(to other: __OwnedSlots<Pointee>) -> Int {
        return other.__at - __at
    }
    func successor() -> __OwnedSlots<Pointee> {
        return advanced(by: 1)
    }
    func predecessor() -> __OwnedSlots<Pointee> {
        return advanced(by: -1)
    }
    func deallocate() {
        __memory.slots = []
    }
    func hash(into hasher: inout Hasher) {
        hasher.combine(__at)
    }
    var debugDescription: String { "0x0000000000000000" }
    static func == (a: __OwnedSlots<Pointee>, b: __OwnedSlots<Pointee>) -> Bool {
        return a.__memory === b.__memory && a.__at == b.__at
    }
    static func < (a: __OwnedSlots<Pointee>, b: __OwnedSlots<Pointee>) -> Bool {
        return a.__at < b.__at
    }
    static func + (p: __OwnedSlots<Pointee>, n: Int) -> __OwnedSlots<Pointee> {
        return p.advanced(by: n)
    }
    static func - (p: __OwnedSlots<Pointee>, n: Int) -> __OwnedSlots<Pointee> {
        return p.advanced(by: -n)
    }
    static func - (p: __OwnedSlots<Pointee>, q: __OwnedSlots<Pointee>) -> Int {
        return p.__at - q.__at
    }
    static func += (p: inout __OwnedSlots<Pointee>, n: Int) {
        p = p.advanced(by: n)
    }
    static func -= (p: inout __OwnedSlots<Pointee>, n: Int) {
        p = p.advanced(by: -n)
    }
}
