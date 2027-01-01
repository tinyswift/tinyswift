// Sorting with comparators, as in Foundation.
enum SortOrder: Hashable, Sendable {
    case forward
    case reverse
}
protocol SortComparator<Compared>: Hashable {
    associatedtype Compared
    var order: SortOrder { get set }
    func compare(_ lhs: Compared, _ rhs: Compared) -> ComparisonResult
}
func __tsOrdered<T: Comparable>(_ a: T, _ b: T, _ order: SortOrder) -> ComparisonResult {
    if a < b {
        return order == .forward ? .orderedAscending : .orderedDescending
    }
    if b < a {
        return order == .forward ? .orderedDescending : .orderedAscending
    }
    return .orderedSame
}
struct ComparableComparator<Compared: Comparable>: SortComparator, Sendable {
    var order: SortOrder
    init(order: SortOrder = .forward) {
        self.order = order
    }
    func compare(_ lhs: Compared, _ rhs: Compared) -> ComparisonResult {
        return __tsOrdered(lhs, rhs, order)
    }
    static func == (a: ComparableComparator<Compared>, b: ComparableComparator<Compared>) -> Bool {
        return a.order == b.order
    }
    func hash(into hasher: inout Hasher) {
        hasher.combine(order)
    }
}
struct KeyPathComparator<Compared>: SortComparator {
    let keyPath: PartialKeyPath<Compared>
    var order: SortOrder
    let __compare: (Compared, Compared, SortOrder) -> ComparisonResult
    init<Value: Comparable>(_ keyPath: KeyPath<Compared, Value>, order: SortOrder = .forward) {
        self.keyPath = keyPath
        self.order = order
        let get = keyPath.__get
        __compare = { (a: Compared, b: Compared, order: SortOrder) in __tsOrdered(get(a), get(b), order) }
    }
    init<Value: Comparable>(_ keyPath: KeyPath<Compared, Value?>, order: SortOrder = .forward) {
        self.keyPath = keyPath
        self.order = order
        let get = keyPath.__get
        __compare = { (a: Compared, b: Compared, order: SortOrder) in
            guard let x = get(a) else {
                if get(b) == nil {
                    return .orderedSame
                }
                return order == .forward ? .orderedAscending : .orderedDescending
            }
            guard let y = get(b) else {
                return order == .forward ? .orderedDescending : .orderedAscending
            }
            return __tsOrdered(x, y, order)
        }
    }
    init<Value, Comparator: SortComparator>(_ keyPath: KeyPath<Compared, Value>, comparator: Comparator) where Comparator.Compared == Value {
        self.keyPath = keyPath
        self.order = comparator.order
        let get = keyPath.__get
        __compare = { (a: Compared, b: Compared, order: SortOrder) in
            var its = comparator
            its.order = order
            return its.compare(get(a), get(b))
        }
    }
    func compare(_ lhs: Compared, _ rhs: Compared) -> ComparisonResult {
        return __compare(lhs, rhs, order)
    }
    static func == (a: KeyPathComparator<Compared>, b: KeyPathComparator<Compared>) -> Bool {
        return a.keyPath == b.keyPath && a.order == b.order
    }
    func hash(into hasher: inout Hasher) {
        hasher.combine(keyPath)
        hasher.combine(order)
    }
}
func __Array_sorted<T>(_ xs: [T], using c: KeyPathComparator<T>) -> [T] {
    return xs.sorted { (a: T, b: T) in c.compare(a, b) == .orderedAscending }
}
func __Array_sort<T>(_ xs: inout [T], using c: KeyPathComparator<T>) {
    xs.sort { (a: T, b: T) in c.compare(a, b) == .orderedAscending }
}
func __Array_sorted<T>(_ xs: [T], using c: [KeyPathComparator<T>]) -> [T] {
    return xs.sorted { (a: T, b: T) in __tsCompared(c, a, b) == .orderedAscending }
}
func __Array_sort<T>(_ xs: inout [T], using c: [KeyPathComparator<T>]) {
    xs.sort { (a: T, b: T) in __tsCompared(c, a, b) == .orderedAscending }
}
func __Array_sorted<T, C: SortComparator>(_ xs: [T], using c: C) -> [T] where C.Compared == T {
    return xs.sorted { (a: T, b: T) in c.compare(a, b) == .orderedAscending }
}
func __Array_sort<T, C: SortComparator>(_ xs: inout [T], using c: C) where C.Compared == T {
    xs.sort { (a: T, b: T) in c.compare(a, b) == .orderedAscending }
}
func __Array_sorted<T, C: SortComparator>(_ xs: [T], using c: [C]) -> [T] where C.Compared == T {
    return xs.sorted { (a: T, b: T) in __tsCompared(c, a, b) == .orderedAscending }
}
func __Array_sort<T, C: SortComparator>(_ xs: inout [T], using c: [C]) where C.Compared == T {
    xs.sort { (a: T, b: T) in __tsCompared(c, a, b) == .orderedAscending }
}
func __tsCompared<C: SortComparator>(_ comparators: [C], _ a: C.Compared, _ b: C.Compared) -> ComparisonResult {
    for c in comparators {
        let result = c.compare(a, b)
        if result != .orderedSame {
            return result
        }
    }
    return .orderedSame
}
func __Array_compare<C: SortComparator>(_ xs: [C], _ a: C.Compared, _ b: C.Compared) -> ComparisonResult {
    return __tsCompared(xs, a, b)
}
// Like `KeyPathComparator`.
struct SortDescriptor<Compared>: SortComparator {
    let keyPath: PartialKeyPath<Compared>?
    var order: SortOrder
    let __compare: (Compared, Compared, SortOrder) -> ComparisonResult
    init<Value: Comparable>(_ keyPath: KeyPath<Compared, Value>, order: SortOrder = .forward) {
        let plain: PartialKeyPath<Compared> = keyPath
        self.keyPath = plain
        self.order = order
        let get = keyPath.__get
        __compare = { (a: Compared, b: Compared, order: SortOrder) in __tsOrdered(get(a), get(b), order) }
    }
    init<Value: Comparable>(_ keyPath: KeyPath<Compared, Value?>, order: SortOrder = .forward) {
        let plain: PartialKeyPath<Compared> = keyPath
        self.keyPath = plain
        self.order = order
        let get = keyPath.__get
        __compare = { (a: Compared, b: Compared, order: SortOrder) in
            guard let x = get(a) else {
                if get(b) == nil {
                    return .orderedSame
                }
                return order == .forward ? .orderedAscending : .orderedDescending
            }
            guard let y = get(b) else {
                return order == .forward ? .orderedDescending : .orderedAscending
            }
            return __tsOrdered(x, y, order)
        }
    }
    func compare(_ lhs: Compared, _ rhs: Compared) -> ComparisonResult {
        return __compare(lhs, rhs, order)
    }
    static func == (a: SortDescriptor<Compared>, b: SortDescriptor<Compared>) -> Bool {
        return a.keyPath == b.keyPath && a.order == b.order
    }
    func hash(into hasher: inout Hasher) {
        hasher.combine(keyPath)
        hasher.combine(order)
    }
}
func __Array_sorted<T>(_ xs: [T], using c: SortDescriptor<T>) -> [T] {
    return xs.sorted { (a: T, b: T) in c.compare(a, b) == .orderedAscending }
}
func __Array_sort<T>(_ xs: inout [T], using c: SortDescriptor<T>) {
    xs.sort { (a: T, b: T) in c.compare(a, b) == .orderedAscending }
}
func __Array_sorted<T>(_ xs: [T], using c: [SortDescriptor<T>]) -> [T] {
    return xs.sorted { (a: T, b: T) in __tsCompared(c, a, b) == .orderedAscending }
}
func __Array_sort<T>(_ xs: inout [T], using c: [SortDescriptor<T>]) {
    xs.sort { (a: T, b: T) in __tsCompared(c, a, b) == .orderedAscending }
}
