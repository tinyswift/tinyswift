// Members of built-in types (see `library_members.rs`): `__Array_prefix(xs,
// 2)` is `xs.prefix(2)`. Slices share the array they are of and keep its
// indices, as Swift's do.
struct ArraySlice<Element>: Sequence, CustomStringConvertible {
    var __base: [Element]
    var startIndex: Int
    var endIndex: Int
    init(__base: [Element], __from: Int, __to: Int) {
        self.__base = __base
        startIndex = __from
        endIndex = __to
    }
    init() {
        __base = []
        startIndex = 0
        endIndex = 0
    }
    init(_ elements: [Element]) {
        __base = elements
        startIndex = 0
        endIndex = elements.count
    }
    init<S: Sequence>(_ elements: S) where S.Element == Element {
        __base = Array(elements)
        startIndex = 0
        endIndex = __base.count
    }
    init(repeating value: Element, count: Int) {
        __base = [Element](repeating: value, count: count)
        startIndex = 0
        endIndex = count
    }
    static func __fromArrayLiteral(_ elements: [Element]) -> ArraySlice<Element> {
        return ArraySlice<Element>(elements)
    }
    var count: Int {
        return endIndex - startIndex
    }
    var isEmpty: Bool {
        return endIndex == startIndex
    }
    var first: Element? {
        return isEmpty ? nil : __base[startIndex]
    }
    var last: Element? {
        return isEmpty ? nil : __base[endIndex - 1]
    }
    var indices: Range<Int> {
        return startIndex..<endIndex
    }
    func index(after i: Int) -> Int {
        return i + 1
    }
    func index(before i: Int) -> Int {
        return i - 1
    }
    func index(_ i: Int, offsetBy n: Int) -> Int {
        return i + n
    }
    func distance(from a: Int, to b: Int) -> Int {
        return b - a
    }
    subscript(position: Int) -> Element {
        get {
            precondition(position >= startIndex && position < endIndex, "Index out of bounds")
            return __base[position]
        }
        set {
            precondition(position >= startIndex && position < endIndex, "Index out of bounds")
            __base[position] = newValue
        }
    }
    subscript(bounds: Range<Int>) -> ArraySlice<Element> {
        return __tsSubSlice(self, bounds.lowerBound, bounds.upperBound)
    }
    func __items() -> [Element] {
        return startIndex == 0 && endIndex == __base.count ? __base : __tsArraySlice(__base, startIndex, endIndex)
    }
    // The same elements at the same indices, in an array of its own.
    mutating func __own() {
        if endIndex != __base.count {
            __tsArrayRemoveLastN(&__base, __base.count - endIndex)
        }
    }
    mutating func append(_ x: Element) {
        __own()
        __base.append(x)
        endIndex += 1
    }
    mutating func append(contentsOf xs: [Element]) {
        __own()
        __base.append(contentsOf: xs)
        endIndex += xs.count
    }
    mutating func append<S: Sequence>(contentsOf xs: S) where S.Element == Element {
        for x in xs {
            append(x)
        }
    }
    mutating func __replace(_ from: Int, _ to: Int, _ new: [Element]) {
        precondition(from >= startIndex && to <= endIndex, "Index out of bounds")
        __own()
        __base.replaceSubrange(from..<to, with: new)
        endIndex += new.count - (to - from)
    }
    mutating func replaceSubrange(_ bounds: Range<Int>, with new: [Element]) {
        __replace(bounds.lowerBound, bounds.upperBound, new)
    }
    mutating func insert(_ x: Element, at i: Int) {
        __replace(i, i, [x])
    }
    mutating func insert(contentsOf xs: [Element], at i: Int) {
        __replace(i, i, xs)
    }
    mutating func remove(at i: Int) -> Element {
        let x = self[i]
        __replace(i, i + 1, [])
        return x
    }
    mutating func removeSubrange(_ bounds: Range<Int>) {
        __replace(bounds.lowerBound, bounds.upperBound, [])
    }
    mutating func removeSubrange(_ bounds: ClosedRange<Int>) {
        __replace(bounds.lowerBound, bounds.upperBound + 1, [])
    }
    mutating func removeAll(keepingCapacity: Bool = false) {
        self = ArraySlice<Element>()
    }
    mutating func removeAll(where shouldBeRemoved: (Element) throws -> Bool) rethrows {
        let xs = try __items().filter { try !shouldBeRemoved($0) }
        __replace(startIndex, endIndex, xs)
    }
    static func + (a: ArraySlice<Element>, b: ArraySlice<Element>) -> ArraySlice<Element> {
        var all = a
        all.append(contentsOf: b.__items())
        return all
    }
    static func + (a: ArraySlice<Element>, b: [Element]) -> ArraySlice<Element> {
        var all = a
        all.append(contentsOf: b)
        return all
    }
    static func + (a: [Element], b: ArraySlice<Element>) -> [Element] {
        return a + b.__items()
    }
    mutating func popFirst() -> Element? {
        if isEmpty {
            return nil
        }
        startIndex += 1
        return __base[startIndex - 1]
    }
    mutating func popLast() -> Element? {
        if isEmpty {
            return nil
        }
        endIndex -= 1
        return __base[endIndex]
    }
    mutating func removeFirst() -> Element {
        precondition(!isEmpty, "Can't remove items from an empty collection")
        startIndex += 1
        return __base[startIndex - 1]
    }
    mutating func removeLast() -> Element {
        precondition(!isEmpty, "Can't remove last element from an empty collection")
        endIndex -= 1
        return __base[endIndex]
    }
    mutating func removeFirst(_ k: Int) {
        precondition(k >= 0 && k <= count, "Can't remove more items from a collection than it contains")
        startIndex += k
    }
    mutating func removeLast(_ k: Int) {
        precondition(k >= 0 && k <= count, "Can't remove more items from a collection than it contains")
        endIndex -= k
    }
    mutating func swapAt(_ i: Int, _ j: Int) {
        precondition(i >= startIndex && i < endIndex && j >= startIndex && j < endIndex, "Index out of bounds")
        __base.swapAt(i, j)
    }
    mutating func __put(_ xs: [Element]) {
        for i in 0..<xs.count {
            __base[startIndex + i] = xs[i]
        }
    }
    mutating func sort(by areInIncreasingOrder: (Element, Element) throws -> Bool) rethrows {
        var xs = __items()
        try xs.sort(by: areInIncreasingOrder)
        __put(xs)
    }
    mutating func reverse() {
        var xs = __items()
        xs.reverse()
        __put(xs)
    }
    func prefix(_ n: Int) -> ArraySlice<Element> {
        precondition(n >= 0, "Can't take a prefix of negative length from a collection")
        return __tsSubSlice(self, startIndex, startIndex + __tsAtMost(n, count))
    }
    func suffix(_ n: Int) -> ArraySlice<Element> {
        precondition(n >= 0, "Can't take a suffix of negative length from a collection")
        return __tsSubSlice(self, endIndex - __tsAtMost(n, count), endIndex)
    }
    func dropFirst(_ n: Int = 1) -> ArraySlice<Element> {
        precondition(n >= 0, "Can't drop a negative number of elements from a collection")
        return __tsSubSlice(self, startIndex + __tsAtMost(n, count), endIndex)
    }
    func dropLast(_ n: Int = 1) -> ArraySlice<Element> {
        precondition(n >= 0, "Can't drop a negative number of elements from a collection")
        return __tsSubSlice(self, startIndex, endIndex - __tsAtMost(n, count))
    }
    func prefix(upTo end: Int) -> ArraySlice<Element> {
        return __tsSubSlice(self, startIndex, end)
    }
    func prefix(through end: Int) -> ArraySlice<Element> {
        return __tsSubSlice(self, startIndex, end + 1)
    }
    func suffix(from start: Int) -> ArraySlice<Element> {
        return __tsSubSlice(self, start, endIndex)
    }
    func __end(_ test: (Element) throws -> Bool) rethrows -> Int {
        var i = startIndex
        while i < endIndex, try test(__base[i]) {
            i += 1
        }
        return i
    }
    func prefix(while test: (Element) throws -> Bool) rethrows -> ArraySlice<Element> {
        let end = try __end(test)
        return __tsSubSlice(self, startIndex, end)
    }
    func drop(while test: (Element) throws -> Bool) rethrows -> ArraySlice<Element> {
        let start = try __end(test)
        return __tsSubSlice(self, start, endIndex)
    }
    func makeIterator() -> __SliceIterator<Element> {
        return __SliceIterator<Element>(__base: __base, __next: startIndex, __end: endIndex)
    }
    var description: String {
        return "\(__items())"
    }
}
extension ArraySlice where Element: Comparable {
    mutating func sort() {
        var xs = __items()
        xs.sort()
        __put(xs)
    }
}
extension ArraySlice: Equatable where Element: Equatable {
    static func == (a: ArraySlice<Element>, b: ArraySlice<Element>) -> Bool {
        if a.count != b.count {
            return false
        }
        for i in 0..<a.count where a.__base[a.startIndex + i] != b.__base[b.startIndex + i] {
            return false
        }
        return true
    }
    func firstIndex(of x: Element) -> Int? {
        for i in indices where __base[i] == x {
            return i
        }
        return nil
    }
    func lastIndex(of x: Element) -> Int? {
        for i in indices.reversed() where __base[i] == x {
            return i
        }
        return nil
    }
}
// `T.Type` (see `metatypes.rs`).
/// The type `Any.Type`.
protocol __AnyMetatype: CustomStringConvertible {
    var __id: Int { get }
}
struct __Metatype<T>: __AnyMetatype {
    init() {}
    init(of value: T) {}
    var description: String {
        return __tsTypeName()
    }
    var __id: Int {
        return __tsTypeId()
    }
}
// The class of an object that may be of a subclass.
func __tsClassType<T>(_ object: T) -> Any.Type {
    return __typeOf(object)
}
func __tsSameType(_ a: Any.Type?, _ b: Any.Type?) -> Bool {
    if let a, let b {
        return a.__id == b.__id
    }
    return a == nil && b == nil
}
struct __SliceIterator<Element>: IteratorProtocol {
    let __base: [Element]
    var __next: Int
    let __end: Int
    mutating func next() -> Element? {
        if __next == __end {
            return nil
        }
        __next += 1
        return __base[__next - 1]
    }
}
func __tsSlice<T>(_ xs: [T], _ lo: Int, _ hi: Int) -> ArraySlice<T> {
    precondition(lo >= 0, "Array index is out of range")
    precondition(hi <= xs.count, "Array index is out of range")
    precondition(lo <= hi, "Range requires lowerBound <= upperBound")
    return ArraySlice<T>(__base: xs, __from: lo, __to: hi)
}
// `a[r]`, where `r` is a value.
func __tsSliceBy<T, R: RangeExpression>(_ xs: [T], _ range: R) -> ArraySlice<T> where R.Bound == Int {
    let r = range.__within(0, xs.count) { $0 + 1 }
    return __tsSlice(xs, r.lowerBound, r.upperBound)
}
func __tsSliceThrough<T>(_ xs: [T], _ lo: Int, _ hi: Int) -> ArraySlice<T> {
    return __tsSlice(xs, lo, hi + 1)
}
func __tsSliceFrom<T>(_ xs: [T], _ lo: Int) -> ArraySlice<T> {
    return __tsSlice(xs, lo, xs.count)
}
func __tsSubSlice<T>(_ xs: ArraySlice<T>, _ lo: Int, _ hi: Int) -> ArraySlice<T> {
    precondition(lo <= hi, "Range requires lowerBound <= upperBound")
    precondition(lo >= xs.startIndex && hi <= xs.endIndex, "Index out of bounds")
    return ArraySlice<T>(__base: xs.__base, __from: lo, __to: hi)
}
func __tsSubSliceThrough<T>(_ xs: ArraySlice<T>, _ lo: Int, _ hi: Int) -> ArraySlice<T> {
    return __tsSubSlice(xs, lo, hi + 1)
}
func __tsSubSliceFrom<T>(_ xs: ArraySlice<T>, _ lo: Int) -> ArraySlice<T> {
    return __tsSubSlice(xs, lo, xs.endIndex)
}
// Slices from the start, which is not 0 for a slice.
func __tsSubSliceUpTo<T>(_ xs: ArraySlice<T>, _ hi: Int) -> ArraySlice<T> {
    return __tsSubSlice(xs, xs.startIndex, hi)
}
func __tsSubSliceUpThrough<T>(_ xs: ArraySlice<T>, _ hi: Int) -> ArraySlice<T> {
    return __tsSubSlice(xs, xs.startIndex, hi + 1)
}
func __tsSubSliceAll<T>(_ xs: ArraySlice<T>) -> ArraySlice<T> {
    return xs
}
// `(a, b) < (c, d)`: by the first values that differ.
func __Tuple_equal2<A: Equatable, B: Equatable>(_ x: (A, B), _ y: (A, B), _ wanted: Bool) -> Bool {
    return (x.0 == y.0 && x.1 == y.1) == wanted
}
func __Tuple_equal3<A: Equatable, B: Equatable, C: Equatable>(_ x: (A, B, C), _ y: (A, B, C), _ wanted: Bool) -> Bool {
    return (x.0 == y.0 && x.1 == y.1 && x.2 == y.2) == wanted
}
func __Tuple_equal4<A: Equatable, B: Equatable, C: Equatable, D: Equatable>(_ x: (A, B, C, D), _ y: (A, B, C, D), _ wanted: Bool) -> Bool {
    return (x.0 == y.0 && x.1 == y.1 && x.2 == y.2 && x.3 == y.3) == wanted
}
func __Tuple_equal5<A: Equatable, B: Equatable, C: Equatable, D: Equatable, E: Equatable>(_ x: (A, B, C, D, E), _ y: (A, B, C, D, E), _ wanted: Bool) -> Bool {
    return (x.0 == y.0 && x.1 == y.1 && x.2 == y.2 && x.3 == y.3 && x.4 == y.4) == wanted
}
func __Tuple_equal6<A: Equatable, B: Equatable, C: Equatable, D: Equatable, E: Equatable, F: Equatable>(_ x: (A, B, C, D, E, F), _ y: (A, B, C, D, E, F), _ wanted: Bool) -> Bool {
    return (x.0 == y.0 && x.1 == y.1 && x.2 == y.2 && x.3 == y.3 && x.4 == y.4 && x.5 == y.5) == wanted
}
func __Tuple_less2<A: Comparable, B: Comparable>(_ x: (A, B), _ y: (A, B), _ orEqual: Bool) -> Bool {
    if x.0 != y.0 {
        return x.0 < y.0
    }
    if x.1 != y.1 {
        return x.1 < y.1
    }
    return orEqual
}
func __Tuple_less3<A: Comparable, B: Comparable, C: Comparable>(_ x: (A, B, C), _ y: (A, B, C), _ orEqual: Bool) -> Bool {
    if x.0 != y.0 {
        return x.0 < y.0
    }
    if x.1 != y.1 {
        return x.1 < y.1
    }
    if x.2 != y.2 {
        return x.2 < y.2
    }
    return orEqual
}
func __Tuple_less4<A: Comparable, B: Comparable, C: Comparable, D: Comparable>(_ x: (A, B, C, D), _ y: (A, B, C, D), _ orEqual: Bool) -> Bool {
    if x.0 != y.0 {
        return x.0 < y.0
    }
    if x.1 != y.1 {
        return x.1 < y.1
    }
    if x.2 != y.2 {
        return x.2 < y.2
    }
    if x.3 != y.3 {
        return x.3 < y.3
    }
    return orEqual
}
func __Tuple_less5<A: Comparable, B: Comparable, C: Comparable, D: Comparable, E: Comparable>(_ x: (A, B, C, D, E), _ y: (A, B, C, D, E), _ orEqual: Bool) -> Bool {
    if x.0 != y.0 {
        return x.0 < y.0
    }
    if x.1 != y.1 {
        return x.1 < y.1
    }
    if x.2 != y.2 {
        return x.2 < y.2
    }
    if x.3 != y.3 {
        return x.3 < y.3
    }
    if x.4 != y.4 {
        return x.4 < y.4
    }
    return orEqual
}
func __Tuple_less6<A: Comparable, B: Comparable, C: Comparable, D: Comparable, E: Comparable, F: Comparable>(_ x: (A, B, C, D, E, F), _ y: (A, B, C, D, E, F), _ orEqual: Bool) -> Bool {
    if x.0 != y.0 {
        return x.0 < y.0
    }
    if x.1 != y.1 {
        return x.1 < y.1
    }
    if x.2 != y.2 {
        return x.2 < y.2
    }
    if x.3 != y.3 {
        return x.3 < y.3
    }
    if x.4 != y.4 {
        return x.4 < y.4
    }
    if x.5 != y.5 {
        return x.5 < y.5
    }
    return orEqual
}
func __Tuple_greater2<A: Comparable, B: Comparable>(_ x: (A, B), _ y: (A, B), _ orEqual: Bool) -> Bool {
    if x.0 != y.0 {
        return x.0 > y.0
    }
    if x.1 != y.1 {
        return x.1 > y.1
    }
    return orEqual
}
func __Tuple_greater3<A: Comparable, B: Comparable, C: Comparable>(_ x: (A, B, C), _ y: (A, B, C), _ orEqual: Bool) -> Bool {
    if x.0 != y.0 {
        return x.0 > y.0
    }
    if x.1 != y.1 {
        return x.1 > y.1
    }
    if x.2 != y.2 {
        return x.2 > y.2
    }
    return orEqual
}
func __Tuple_greater4<A: Comparable, B: Comparable, C: Comparable, D: Comparable>(_ x: (A, B, C, D), _ y: (A, B, C, D), _ orEqual: Bool) -> Bool {
    if x.0 != y.0 {
        return x.0 > y.0
    }
    if x.1 != y.1 {
        return x.1 > y.1
    }
    if x.2 != y.2 {
        return x.2 > y.2
    }
    if x.3 != y.3 {
        return x.3 > y.3
    }
    return orEqual
}
func __Tuple_greater5<A: Comparable, B: Comparable, C: Comparable, D: Comparable, E: Comparable>(_ x: (A, B, C, D, E), _ y: (A, B, C, D, E), _ orEqual: Bool) -> Bool {
    if x.0 != y.0 {
        return x.0 > y.0
    }
    if x.1 != y.1 {
        return x.1 > y.1
    }
    if x.2 != y.2 {
        return x.2 > y.2
    }
    if x.3 != y.3 {
        return x.3 > y.3
    }
    if x.4 != y.4 {
        return x.4 > y.4
    }
    return orEqual
}
func __Tuple_greater6<A: Comparable, B: Comparable, C: Comparable, D: Comparable, E: Comparable, F: Comparable>(_ x: (A, B, C, D, E, F), _ y: (A, B, C, D, E, F), _ orEqual: Bool) -> Bool {
    if x.0 != y.0 {
        return x.0 > y.0
    }
    if x.1 != y.1 {
        return x.1 > y.1
    }
    if x.2 != y.2 {
        return x.2 > y.2
    }
    if x.3 != y.3 {
        return x.3 > y.3
    }
    if x.4 != y.4 {
        return x.4 > y.4
    }
    if x.5 != y.5 {
        return x.5 > y.5
    }
    return orEqual
}
// Of sequences, which may go on forever: these stop where they know enough.
func __Sequence_prefix<S: Sequence>(_ s: S, _ n: Int) -> ArraySlice<S.Element> {
    precondition(n >= 0, "Can't take a prefix of negative length from a sequence")
    var out: [S.Element] = []
    if n > 0 {
        for x in s {
            out.append(x)
            if out.count == n {
                break
            }
        }
    }
    return ArraySlice<S.Element>(out)
}
func __Sequence_prefixWhile<S: Sequence>(_ s: S, _ test: (S.Element) throws -> Bool) rethrows -> [S.Element] {
    var out: [S.Element] = []
    for x in s {
        if try !test(x) {
            break
        }
        out.append(x)
    }
    return out
}
func __Sequence_firstWhere<S: Sequence>(_ s: S, _ test: (S.Element) throws -> Bool) rethrows -> S.Element? {
    for x in s {
        if try test(x) {
            return x
        }
    }
    return nil
}
func __Sequence_containsWhere<S: Sequence>(_ s: S, _ test: (S.Element) throws -> Bool) rethrows -> Bool {
    for x in s {
        if try test(x) {
            return true
        }
    }
    return false
}
func __Sequence_allSatisfy<S: Sequence>(_ s: S, _ test: (S.Element) throws -> Bool) rethrows -> Bool {
    for x in s {
        if try !test(x) {
            return false
        }
    }
    return true
}
func __Sequence_contains<S: Sequence>(_ s: S, _ x: S.Element) -> Bool where S.Element: Equatable {
    for y in s {
        if y == x {
            return true
        }
    }
    return false
}
func __Array_prefix<T>(_ xs: [T], _ n: Int) -> ArraySlice<T> {
    return ArraySlice<T>(xs).prefix(n)
}
func __Array_suffix<T>(_ xs: [T], _ n: Int) -> ArraySlice<T> {
    return ArraySlice<T>(xs).suffix(n)
}
func __Array_dropFirst<T>(_ xs: [T], _ n: Int = 1) -> ArraySlice<T> {
    return ArraySlice<T>(xs).dropFirst(n)
}
func __Array_dropLast<T>(_ xs: [T], _ n: Int = 1) -> ArraySlice<T> {
    return ArraySlice<T>(xs).dropLast(n)
}
func __Array_prefix<T>(_ xs: [T], upTo end: Int) -> ArraySlice<T> {
    return ArraySlice<T>(xs).prefix(upTo: end)
}
func __Array_prefix<T>(_ xs: [T], through end: Int) -> ArraySlice<T> {
    return ArraySlice<T>(xs).prefix(through: end)
}
func __Array_suffix<T>(_ xs: [T], from start: Int) -> ArraySlice<T> {
    return ArraySlice<T>(xs).suffix(from: start)
}
func __Array_prefix<T>(_ xs: [T], while test: (T) throws -> Bool) rethrows -> ArraySlice<T> {
    return try ArraySlice<T>(xs).prefix(while: test)
}
func __Array_drop<T>(_ xs: [T], while test: (T) throws -> Bool) rethrows -> ArraySlice<T> {
    return try ArraySlice<T>(xs).drop(while: test)
}
func __Array_count<T>(_ xs: [T], where test: (T) throws -> Bool) rethrows -> Int {
    var n = 0
    for x in xs where try test(x) {
        n += 1
    }
    return n
}
func __Array_elementsEqual<T: Equatable, S: Sequence>(_ xs: [T], _ other: S) -> Bool where S.Element == T {
    return xs == __tsCollect(other)
}
func __Array_starts<T: Equatable, S: Sequence>(_ xs: [T], with other: S) -> Bool where S.Element == T {
    let start = __tsCollect(other)
    if start.count > xs.count {
        return false
    }
    for i in 0..<start.count where start[i] != xs[i] {
        return false
    }
    return true
}
func __Array_lexicographicallyPrecedes<T: Comparable, S: Sequence>(_ xs: [T], _ other: S) -> Bool
where S.Element == T {
    let ys = __tsCollect(other)
    for i in 0..<__tsAtMost(xs.count, ys.count) {
        if xs[i] < ys[i] {
            return true
        }
        if ys[i] < xs[i] {
            return false
        }
    }
    return xs.count < ys.count
}
func __Array_elementsEqual<T, S: Sequence>(
    _ xs: [T], _ other: S, by same: (T, S.Element) throws -> Bool
) rethrows -> Bool {
    let ys = __tsCollect(other)
    if xs.count != ys.count {
        return false
    }
    return try __Array_starts(xs, with: ys, by: same)
}
func __Array_starts<T, S: Sequence>(
    _ xs: [T], with other: S, by same: (T, S.Element) throws -> Bool
) rethrows -> Bool {
    let start = __tsCollect(other)
    if start.count > xs.count {
        return false
    }
    for i in 0..<start.count {
        if try !same(xs[i], start[i]) {
            return false
        }
    }
    return true
}
func __Array_lexicographicallyPrecedes<T, S: Sequence>(
    _ xs: [T], _ other: S, by before: (T, T) throws -> Bool
) rethrows -> Bool where S.Element == T {
    let ys = __tsCollect(other)
    for i in 0..<__tsAtMost(xs.count, ys.count) {
        if try before(xs[i], ys[i]) {
            return true
        }
        if try before(ys[i], xs[i]) {
            return false
        }
    }
    return xs.count < ys.count
}
func __tsSplit<T>(
    _ xs: [T], _ most: Int, _ omit: Bool, _ isSeparator: (T) throws -> Bool
) rethrows -> [ArraySlice<T>] {
    precondition(most >= 0, "Must take zero or more splits")
    var out: [ArraySlice<T>] = []
    var start = 0
    var i = 0
    while i < xs.count && out.count < most {
        if try isSeparator(xs[i]) {
            if i > start || !omit {
                out.append(__tsSlice(xs, start, i))
            }
            start = i + 1
        }
        i += 1
    }
    if start < xs.count || !omit {
        out.append(__tsSlice(xs, start, xs.count))
    }
    return out
}
func __Array_split<T: Equatable>(
    _ xs: [T], separator: T, maxSplits: Int = 9_223_372_036_854_775_807, omittingEmptySubsequences: Bool = true
) -> [ArraySlice<T>] {
    return __tsSplit(xs, maxSplits, omittingEmptySubsequences) { $0 == separator }
}
func __Array_split<T>(
    _ xs: [T], maxSplits: Int = 9_223_372_036_854_775_807, omittingEmptySubsequences: Bool = true,
    whereSeparator isSeparator: (T) throws -> Bool
) rethrows -> [ArraySlice<T>] {
    return try __tsSplit(xs, maxSplits, omittingEmptySubsequences, isSeparator)
}
// `filter` in an extension of a protocol of sequences (see token_rules.rs).
func __tsFiltered<S: Sequence>(_ all: S, _ test: (S.Element) throws -> Bool) rethrows -> [S.Element] {
    var out: [S.Element] = []
    for x in all {
        if try test(x) {
            out.append(x)
        }
    }
    return out
}
func __Array_partition<T>(_ xs: inout [T], by second: (T) throws -> Bool) rethrows -> Int {
    var lo = 0
    var hi = xs.count
    while true {
        while lo < hi, try !second(xs[lo]) {
            lo += 1
        }
        if lo >= hi {
            return lo
        }
        hi -= 1
        while lo < hi, try second(xs[hi]) {
            hi -= 1
        }
        if lo >= hi {
            return lo
        }
        xs.swapAt(lo, hi)
        lo += 1
    }
}
func __Array_reduce<T, R>(_ xs: [T], into initial: R, _ update: (inout R, T) throws -> Void) rethrows -> R {
    var result = initial
    for x in xs {
        try update(&result, x)
    }
    return result
}
func __Dictionary_reduce<K: Hashable, V, R>(
    _ d: [K: V], into initial: R, _ update: (inout R, (key: K, value: V)) throws -> Void
) rethrows -> R {
    var result = initial
    for x in d {
        try update(&result, x)
    }
    return result
}
func __String_reduce<R>(_ s: String, into initial: R, _ update: (inout R, Character) throws -> Void) rethrows -> R {
    var result = initial
    for c in s {
        try update(&result, c)
    }
    return result
}
func __Array_get_startIndex<T>(_ xs: [T]) -> Int {
    return 0
}
func __Array_get_endIndex<T>(_ xs: [T]) -> Int {
    return xs.count
}
func __Array_get_indices<T>(_ xs: [T]) -> Range<Int> {
    return 0..<xs.count
}
func __Array_get_capacity<T>(_ xs: [T]) -> Int {
    return xs.__capacity
}
func __Array_get_lazy<T>(_ xs: [T]) -> [T] {
    return xs
}
func __Array_index<T>(_ xs: [T], after i: Int) -> Int {
    return i + 1
}
func __Array_index<T>(_ xs: [T], before i: Int) -> Int {
    return i - 1
}
func __Array_index<T>(_ xs: [T], _ i: Int, offsetBy n: Int) -> Int {
    return i + n
}
func __Array_index<T>(_ xs: [T], _ i: Int, offsetBy n: Int, limitedBy limit: Int) -> Int? {
    let room = limit - i
    if n > 0 ? room >= 0 && room < n : room <= 0 && n < room {
        return nil
    }
    return i + n
}
func __Array_formIndex<T>(_ xs: [T], after i: inout Int) {
    i += 1
}
func __Array_formIndex<T>(_ xs: [T], before i: inout Int) {
    i -= 1
}
func __Array_formIndex<T>(_ xs: [T], _ i: inout Int, offsetBy n: Int) {
    i += n
}
func __Array_distance<T>(_ xs: [T], from a: Int, to b: Int) -> Int {
    return b - a
}
func __Array_reserveCapacity<T>(_ xs: inout [T], _ n: Int) {
    xs.__reserve(n)
}
func __Array_removeAll<T>(_ xs: inout [T], keepingCapacity: Bool) {
    if keepingCapacity {
        let n = xs.__capacity
        xs.removeAll()
        xs.__reserve(n)
    } else {
        xs.removeAll()
    }
}
func __Array_reverse<T>(_ xs: inout [T]) {
    var i = 0
    var j = xs.count - 1
    while i < j {
        xs.swapAt(i, j)
        i += 1
        j -= 1
    }
}
func __tsReplace<T, S: Sequence>(_ xs: inout [T], _ lo: Int, _ hi: Int, _ other: S) where S.Element == T {
    let new = __tsCollect(other)
    precondition(lo >= 0, "Array replace: subrange start is negative")
    precondition(hi <= xs.count, "Array replace: subrange extends past the end")
    if hi - lo == new.count {
        for i in 0..<new.count {
            xs[lo + i] = new[i]
        }
        return
    }
    let rest = __tsArraySlice(xs, hi, xs.count)
    __tsArrayRemoveLastN(&xs, xs.count - lo)
    xs.append(contentsOf: new)
    xs.append(contentsOf: rest)
}
func __tsReplaceFrom<T, S: Sequence>(_ xs: inout [T], _ lo: Int, _ other: S) where S.Element == T {
    __tsReplace(&xs, lo, xs.count, other)
}
func __Array_replaceSubrange<T, R: RangeExpression, S: Sequence>(_ xs: inout [T], _ subrange: R, with new: S)
where S.Element == T, R.Bound == Int {
    let r = subrange.__within(0, xs.count) { $0 + 1 }
    __tsReplace(&xs, r.lowerBound, r.upperBound, new)
}
func __Array_removeSubrange<T, R: RangeExpression>(_ xs: inout [T], _ subrange: R) where R.Bound == Int {
    let r = subrange.__within(0, xs.count) { $0 + 1 }
    let none: [T] = []
    __tsReplace(&xs, r.lowerBound, r.upperBound, none)
}
func __Array_insert<T, S: Sequence>(_ xs: inout [T], contentsOf new: S, at i: Int) where S.Element == T {
    __tsReplace(&xs, i, i, new)
}
func __Array_joined<T>(_ xs: [[T]]) -> [T] {
    var out: [T] = []
    for x in xs {
        out.append(contentsOf: x)
    }
    return out
}
// (Of other sequences than arrays: `[0..<2, 5..<7].joined()`.)
func __Array_joined<S: Sequence>(_ xs: [S]) -> [S.Element] {
    var out: [S.Element] = []
    for x in xs {
        for y in x {
            out.append(y)
        }
    }
    return out
}
func __Array_joined<T, S: Sequence>(_ xs: [[T]], separator: S) -> [T] where S.Element == T {
    let between = Array(separator)
    var out: [T] = []
    for (i, x) in xs.enumerated() {
        if i > 0 {
            out.append(contentsOf: between)
        }
        out.append(contentsOf: x)
    }
    return out
}
func __Array_makeIterator<T>(_ xs: [T]) -> __SliceIterator<T> {
    return __SliceIterator<T>(__base: xs, __next: 0, __end: xs.count)
}
func __Int_init() -> Int {
    return 0
}
func __Int8_init() -> Int8 {
    return 0
}
func __Int16_init() -> Int16 {
    return 0
}
func __Int32_init() -> Int32 {
    return 0
}
func __Int64_init() -> Int64 {
    return 0
}
func __UInt_init() -> UInt {
    return 0
}
func __UInt8_init() -> UInt8 {
    return 0
}
func __UInt8_init(ascii v: Unicode.Scalar) -> UInt8 {
    precondition(v.value < 128, "Code point value does not fit into ASCII")
    return UInt8(v.value)
}
func __UInt16_init() -> UInt16 {
    return 0
}
func __UInt32_init() -> UInt32 {
    return 0
}
func __UInt64_init() -> UInt64 {
    return 0
}
func __Float_init() -> Float {
    return 0
}
func __Double_init() -> Double {
    return 0
}
func __Bool_init() -> Bool {
    return false
}
func __String_init() -> String {
    return ""
}
func __String_formIndex(_ s: String, after i: inout String.Index) {
    i = s.index(after: i)
}
func __String_formIndex(_ s: String, before i: inout String.Index) {
    i = s.index(before: i)
}
func __String_formIndex(_ s: String, _ i: inout String.Index, offsetBy n: Int) {
    i = s.index(i, offsetBy: n)
}
func __String_makeIterator(_ s: String) -> __SliceIterator<Character> {
    let all = Array(s)
    return __SliceIterator<Character>(__base: all, __next: 0, __end: all.count)
}
func __Dictionary_enumerated<K, V>(_ d: [K: V]) -> [(offset: Int, element: (key: K, value: V))] {
    return __tsDictPairs(d).enumerated()
}
func __Dictionary_reversed<K, V>(_ d: [K: V]) -> [(key: K, value: V)] {
    return __tsDictPairs(d).reversed()
}
func __Dictionary_makeIterator<K, V>(_ d: [K: V]) -> __SliceIterator<(key: K, value: V)> {
    let all = __tsDictPairs(d)
    return __SliceIterator<(key: K, value: V)>(__base: all, __next: 0, __end: all.count)
}
func __Dictionary_init<K: Hashable, V, S: Sequence>(uniqueKeysWithValues pairs: S) -> [K: V]
where S.Element == (K, V) {
    var out: [K: V] = [:]
    for (k, v) in __tsCollect(pairs) {
        precondition(out[k] == nil, "Duplicate values for key: '\(k)'")
        out[k] = v
    }
    return out
}
func __Dictionary_init<K: Hashable, V, S: Sequence>(
    _ pairs: S, uniquingKeysWith combine: (V, V) throws -> V
) rethrows -> [K: V] where S.Element == (K, V) {
    var out: [K: V] = [:]
    for (k, v) in __tsCollect(pairs) {
        if let old = out[k] {
            out[k] = try combine(old, v)
        } else {
            out[k] = v
        }
    }
    return out
}
func __Dictionary_init<K: Hashable, S: Sequence>(
    grouping values: S, by key: (S.Element) throws -> K
) rethrows -> [K: [S.Element]] {
    var out: [K: [S.Element]] = [:]
    for x in __tsCollect(values) {
        let k = try key(x)
        out[k, default: []].append(x)
    }
    return out
}
func __Dictionary_init<K: Hashable, V>(minimumCapacity: Int) -> [K: V] {
    return [:]
}
func __Dictionary_shuffled<K, V>(_ d: [K: V]) -> [(key: K, value: V)] {
    return Array(d).shuffled()
}
func __Dictionary_randomElement<K, V>(_ d: [K: V]) -> (key: K, value: V)? {
    return Array(d).randomElement()
}
func __Dictionary_get_first<K, V>(_ d: [K: V]) -> (key: K, value: V)? {
    return __tsDictPairs(d).first
}
func __Dictionary_reserveCapacity<K, V>(_ d: inout [K: V], _ n: Int) {
}
func __Dictionary_removeAll<K, V>(_ d: inout [K: V], keepingCapacity: Bool) {
    d.removeAll()
}
func __Dictionary_merge<K, V>(_ d: inout [K: V], _ other: [K: V], uniquingKeysWith combine: (V, V) throws -> V) rethrows {
    for (k, v) in other {
        if let old = d[k] {
            d[k] = try combine(old, v)
        } else {
            d[k] = v
        }
    }
}
func __Dictionary_merging<K, V>(
    _ d: [K: V], _ other: [K: V], uniquingKeysWith combine: (V, V) throws -> V
) rethrows -> [K: V] {
    var out = d
    try __Dictionary_merge(&out, other, uniquingKeysWith: combine)
    return out
}
func __String_reserveCapacity(_ s: inout String, _ n: Int) {
}
func __String_removeAll(_ s: inout String, keepingCapacity: Bool = false) {
    s = ""
}
func __String_removeAll(_ s: inout String, where test: (Character) throws -> Bool) rethrows {
    s = try s.filter { try !test($0) }
}
func __String_replaceSubrange<R: RangeExpression>(_ s: inout String, _ range: R, with new: String)
where R.Bound == __StringIndex {
    let text = s
    let r = range.__within(text.startIndex, text.endIndex) { text.index(after: $0) }
    let lo = __tsStrOffset(s, r.lowerBound)
    let hi = __tsStrOffset(s, r.upperBound)
    s = _tsSubstring(s, 0, lo) + new + _tsSubstring(s, hi, _tsStrCount(s))
}
func __String_replacingCharacters<R: RangeExpression>(_ s: String, in range: R, with new: String) -> String
where R.Bound == __StringIndex {
    var changed = s
    __String_replaceSubrange(&changed, range, with: new)
    return changed
}
func __String_removeSubrange<R: RangeExpression>(_ s: inout String, _ r: R) where R.Bound == __StringIndex {
    __String_replaceSubrange(&s, r, with: "")
}
func __String_insert(_ s: inout String, _ c: Character, at i: __StringIndex) {
    __String_insert(&s, contentsOf: String(c), at: i)
}
func __String_insert(_ s: inout String, contentsOf new: String, at i: __StringIndex) {
    if i == __tsStrEndIndex(s) {
        s += new
        return
    }
    let at = __tsStrOffset(s, i)
    if _tsStrCount(new) > 0 {
        s += new
        _tsStrMoveEnd(s, at, new)
    }
}
func __String_remove(_ s: inout String, at i: __StringIndex) -> Character {
    let c = __tsStrCharAt(s, i)
    let at = __tsStrOffset(s, i)
    s = _tsSubstring(s, 0, at) + _tsSubstring(s, _tsGraphemeEnd(s, at), _tsStrCount(s))
    return c
}
func __String_removeFirst(_ s: inout String) -> Character {
    guard let c = s.first else {
        fatalError("Can't remove first element from an empty collection")
    }
    s = __tsStrDropFirst(s).description
    return c
}
func __String_removeLast(_ s: inout String) -> Character {
    guard let c = s.last else {
        fatalError("Can't remove last element from an empty collection")
    }
    s = __tsStrDropLast(s).description
    return c
}
func __String_removeFirst(_ s: inout String, _ n: Int) {
    precondition(n <= s.count, "Can't remove more items from a collection than it contains")
    s = __tsStrDropFirst(s, n).description
}
func __String_removeLast(_ s: inout String, _ n: Int) {
    precondition(n <= s.count, "Can't remove more items from a collection than it contains")
    s = __tsStrDropLast(s, n).description
}
func __String_popLast(_ s: inout String) -> Character? {
    return s.isEmpty ? nil : __String_removeLast(&s)
}
func __Array_get_underestimatedCount<T>(_ xs: [T]) -> Int {
    return xs.count
}
func __String_get_underestimatedCount(_ xs: String) -> Int {
    return xs.count
}
func __Dictionary_get_underestimatedCount<K, V>(_ xs: [K: V]) -> Int {
    return xs.count
}
func __String_get_indices(_ s: String) -> [__StringIndex] {
    var out: [__StringIndex] = []
    var i = __tsStrStartIndex(s)
    let end = __tsStrEndIndex(s)
    while i < end {
        out.append(i)
        i = __tsStrIndexAfter(s, after: i)
    }
    return out
}
func __String_get_utf16(_ s: String) -> [UInt16] {
    var out: [UInt16] = []
    for u in s.unicodeScalars {
        if u.value < 65536 {
            out.append(UInt16(u.value))
        } else {
            let v = u.value - 65536
            out.append(UInt16(55296 + (v >> 10)))
            out.append(UInt16(56320 + (v & 1023)))
        }
    }
    return out
}
func __String_prefix(_ s: String, while test: (Character) throws -> Bool) rethrows -> Substring {
    return try Substring(s).prefix(while: test)
}
func __String_drop(_ s: String, while test: (Character) throws -> Bool) rethrows -> Substring {
    return try Substring(s).drop(while: test)
}
func __String_elementsEqual<S: Sequence>(
    _ s: String, _ other: S, by same: (Character, S.Element) throws -> Bool
) rethrows -> Bool {
    return try __Array_elementsEqual(Array(s), other, by: same)
}
func __String_starts<S: Sequence>(
    _ s: String, with other: S, by same: (Character, S.Element) throws -> Bool
) rethrows -> Bool {
    return try __Array_starts(Array(s), with: other, by: same)
}
func __String_starts<S: Sequence>(_ s: String, with other: S) -> Bool where S.Element == Character {
    return __Array_starts(Array(s), with: other)
}
func __String_lexicographicallyPrecedes<S: Sequence>(_ s: String, _ other: S) -> Bool where S.Element == Character {
    return __Array_lexicographicallyPrecedes(Array(s), other)
}
func __String_lexicographicallyPrecedes(
    _ s: String, _ other: String, by before: (Character, Character) throws -> Bool
) rethrows -> Bool {
    return try __Array_lexicographicallyPrecedes(Array(s), Array(other), by: before)
}
func __String_elementsEqual(_ s: String, _ other: String) -> Bool {
    return s == other
}
func swap<T: ~Copyable>(_ a: inout T, _ b: inout T) {
    let x = consume a
    a = consume b
    b = consume x
}
func exchange<T: ~Copyable>(_ item: inout T, with newValue: consuming T) -> T {
    let old = consume item
    item = newValue
    return old
}
func assert(_ condition: @autoclosure () -> Bool, _ message: @autoclosure () -> String = "") {
    precondition(condition(), message())
}
func assertionFailure(_ message: @autoclosure () -> String = "") {
    let text = message()
    fatalError(text)
}
func preconditionFailure(_ message: @autoclosure () -> String = "") -> Never {
    let text = message()
    fatalError(text)
}
// Pointers.
func __UnsafePointer_successor<T>(_ p: UnsafePointer<T>) -> UnsafePointer<T> {
    return p + 1
}
func __UnsafePointer_predecessor<T>(_ p: UnsafePointer<T>) -> UnsafePointer<T> {
    return p - 1
}
func __UnsafePointer_distance<T>(_ p: UnsafePointer<T>, to end: UnsafePointer<T>) -> Int {
    return UnsafeRawPointer(p).distance(to: UnsafeRawPointer(end)) / __tsStride(p)
}
func __tsForward<T>(_ p: inout UnsafeMutablePointer<T>, _ n: Int) {
    p = p + n
}
func __tsForwardConst<T>(_ p: inout UnsafePointer<T>, _ n: Int) {
    p = p + n
}
func __tsBack<T>(_ p: inout UnsafeMutablePointer<T>, _ n: Int) {
    p = p - n
}
func __tsBackConst<T>(_ p: inout UnsafePointer<T>, _ n: Int) {
    p = p - n
}
func __tsForwardRaw(_ p: inout UnsafeMutableRawPointer, _ n: Int) {
    p = p.advanced(by: n)
}
func __tsForwardConstRaw(_ p: inout UnsafeRawPointer, _ n: Int) {
    p = p.advanced(by: n)
}
func __tsBackRaw(_ p: inout UnsafeMutableRawPointer, _ n: Int) {
    p = p.advanced(by: 0 - n)
}
func __tsBackConstRaw(_ p: inout UnsafeRawPointer, _ n: Int) {
    p = p.advanced(by: 0 - n)
}
func __tsRawGap(_ end: UnsafeRawPointer, _ p: UnsafeRawPointer) -> Int {
    return p.distance(to: end)
}
func __tsPointerGap<T>(_ end: UnsafePointer<T>, _ p: UnsafePointer<T>) -> Int {
    return __UnsafePointer_distance(p, to: end)
}
func __UnsafeMutablePointer_successor<T>(_ p: UnsafeMutablePointer<T>) -> UnsafeMutablePointer<T> {
    return p + 1
}
func __UnsafeMutablePointer_predecessor<T>(_ p: UnsafeMutablePointer<T>) -> UnsafeMutablePointer<T> {
    return p - 1
}
func __UnsafeMutablePointer_move<T>(_ p: UnsafeMutablePointer<T>) -> T {
    return p.pointee
}
func __UnsafeMutablePointer_deinitialize<T>(_ p: UnsafeMutablePointer<T>, count: Int = 1) -> UnsafeMutableRawPointer {
    return UnsafeMutableRawPointer(p)
}
func __UnsafeMutablePointer_update<T>(_ p: UnsafeMutablePointer<T>, repeating value: T, count: Int) {
    p.initialize(repeating: value, count: count)
}
func __UnsafeMutablePointer_update<T>(_ p: UnsafeMutablePointer<T>, from source: UnsafePointer<T>, count: Int) {
    if Int(bitPattern: UnsafeRawPointer(source)) < Int(bitPattern: UnsafeRawPointer(p)) {
        for i in (0..<count).reversed() {
            p[i] = source[i]
        }
    } else {
        for i in 0..<count {
            p[i] = source[i]
        }
    }
}
func __UnsafeMutablePointer_initialize<T>(_ p: UnsafeMutablePointer<T>, from source: UnsafePointer<T>, count: Int) {
    p.update(from: source, count: count)
}
func __UnsafeMutablePointer_moveInitialize<T>(
    _ p: UnsafeMutablePointer<T>, from source: UnsafeMutablePointer<T>, count: Int
) {
    p.update(from: source, count: count)
}
func __UnsafeMutablePointer_moveUpdate<T>(
    _ p: UnsafeMutablePointer<T>, from source: UnsafeMutablePointer<T>, count: Int
) {
    p.update(from: source, count: count)
}
func __UnsafeMutablePointer_withMemoryRebound<T, U, R>(
    _ p: UnsafeMutablePointer<T>, to type: U.Type, capacity: Int, _ body: (UnsafeMutablePointer<U>) throws -> R
) rethrows -> R {
    return try body(UnsafeMutableRawPointer(p).assumingMemoryBound(to: U.self))
}
func __UnsafePointer_withMemoryRebound<T, U, R>(
    _ p: UnsafePointer<T>, to type: U.Type, capacity: Int, _ body: (UnsafePointer<U>) throws -> R
) rethrows -> R {
    return try body(UnsafeRawPointer(p).assumingMemoryBound(to: U.self))
}
func __UnsafeRawPointer_advanced(_ p: UnsafeRawPointer, by n: Int) -> UnsafeRawPointer {
    return UnsafeRawPointer(p.assumingMemoryBound(to: UInt8.self) + n)
}
func __UnsafeRawPointer_distance(_ p: UnsafeRawPointer, to end: UnsafeRawPointer) -> Int {
    return Int(bitPattern: end) - Int(bitPattern: p)
}
func __UnsafeRawPointer_load<T>(_ p: UnsafeRawPointer, fromByteOffset offset: Int = 0, as type: T.Type) -> T {
    return p.advanced(by: offset).assumingMemoryBound(to: T.self).pointee
}
func __UnsafeRawPointer_loadUnaligned<T>(_ p: UnsafeRawPointer, fromByteOffset offset: Int = 0, as type: T.Type) -> T {
    let from = p.advanced(by: offset).assumingMemoryBound(to: UInt8.self)
    let value = UnsafeMutablePointer<T>.allocate(capacity: 1)
    defer { value.deallocate() }
    let bytes = UnsafeMutableRawPointer(value).assumingMemoryBound(to: UInt8.self)
    for i in 0..<__tsStride(UnsafePointer(value)) {
        bytes[i] = from[i]
    }
    return value.pointee
}
func __UnsafeMutableRawPointer_advanced(_ p: UnsafeMutableRawPointer, by n: Int) -> UnsafeMutableRawPointer {
    return UnsafeMutableRawPointer(p.assumingMemoryBound(to: UInt8.self) + n)
}
func __UnsafeMutableRawPointer_storeBytes<T>(
    _ p: UnsafeMutableRawPointer, of value: T, toByteOffset offset: Int = 0, as type: T.Type
) {
    let to = p.advanced(by: offset).assumingMemoryBound(to: UInt8.self)
    let stored = UnsafeMutablePointer<T>.allocate(capacity: 1)
    defer { stored.deallocate() }
    stored.pointee = value
    let bytes = UnsafeMutableRawPointer(stored).assumingMemoryBound(to: UInt8.self)
    for i in 0..<__tsStride(UnsafePointer(stored)) {
        to[i] = bytes[i]
    }
}
func __UnsafeMutableRawPointer_copyMemory(_ p: UnsafeMutableRawPointer, from source: UnsafeRawPointer, byteCount: Int) {
    p.assumingMemoryBound(to: UInt8.self).update(from: source.assumingMemoryBound(to: UInt8.self), count: byteCount)
}
func __UnsafeMutableRawPointer_initializeMemory<T>(
    _ p: UnsafeMutableRawPointer, as type: T.Type, repeating value: T, count: Int
) -> UnsafeMutablePointer<T> {
    let typed = p.assumingMemoryBound(to: T.self)
    typed.initialize(repeating: value, count: count)
    return typed
}
func __UnsafeMutableRawPointer_initializeMemory<T>(
    _ p: UnsafeMutableRawPointer, as type: T.Type, to value: T
) -> UnsafeMutablePointer<T> {
    let typed = p.assumingMemoryBound(to: T.self)
    typed.initialize(to: value)
    return typed
}
func __UnsafeMutableRawPointer_deallocate(_ p: UnsafeMutableRawPointer) {
    p.assumingMemoryBound(to: UInt8.self).deallocate()
}
func __tsRawAllocate(byteCount: Int, alignment: Int) -> UnsafeMutableRawPointer {
    precondition(alignment <= 16 || alignment & (alignment - 1) == 0, "alignment is not a power of two")
    return UnsafeMutableRawPointer(UnsafeMutablePointer<UInt8>.allocate(capacity: byteCount))
}
func __tsStride<T>(_ p: UnsafePointer<T>) -> Int {
    return Int(bitPattern: UnsafeRawPointer(p + 1)) - Int(bitPattern: UnsafeRawPointer(p))
}
func __Character_get_isWholeNumber(_ c: Character) -> Bool {
    return c.wholeNumberValue != nil
}
func __Character_get_hexDigitValue(_ c: Character) -> Int? {
    let all = c.unicodeScalars
    if all.count != 1 {
        return nil
    }
    let v = Int(all[0].value)
    // (The wide ones of Asian text too.)
    let digit = v >= 0xFF10 ? v - 0xFF10 + 0x30 : v
    switch digit {
    case 0x30...0x39:
        return digit - 0x30
    case 0x41...0x46:
        return digit - 0x41 + 10
    case 0x61...0x66:
        return digit - 0x61 + 10
    default:
        return nil
    }
}
func __Character_get_isHexDigit(_ c: Character) -> Bool {
    return c.hexDigitValue != nil
}
func __Character_get_isCased(_ c: Character) -> Bool {
    if c.isUppercase || c.isLowercase {
        return true
    }
    // Titlecase letters, such as U+01C5.
    let all = c.unicodeScalars
    switch all.count == 1 ? all[0].value : 0 {
    case 0x1C5, 0x1C8, 0x1CB, 0x1F2, 0x1F88...0x1F8F, 0x1F98...0x1F9F, 0x1FA8...0x1FAF, 0x1FBC, 0x1FCC, 0x1FFC:
        return true
    default:
        return false
    }
}
// `UInt8.random(in: 1...6)`; those of `Int` and `Double` are in `stdlib.rs`.
func __tsRandomIn<T: FixedWidthInteger>(_ range: Range<T>) -> T {
    precondition(range.lowerBound < range.upperBound, "Can't get random value with an empty range")
    let span = UInt64(truncatingIfNeeded: range.upperBound &- range.lowerBound)
    let kept = T.bitWidth == 64 ? span : span & ((1 << UInt64(T.bitWidth)) - 1)
    return range.lowerBound &+ T(truncatingIfNeeded: __tsRandomBelow(kept))
}
func __tsRandomIn<T: FixedWidthInteger>(_ range: ClosedRange<T>) -> T {
    let low = range.lowerBound
    if low == T.min && range.upperBound == T.max {
        return T(truncatingIfNeeded: __tsRandomNext())
    }
    let span = UInt64(truncatingIfNeeded: range.upperBound &- low)
    let kept = T.bitWidth == 64 ? span : span & ((1 << UInt64(T.bitWidth)) - 1)
    return low &+ T(truncatingIfNeeded: __tsRandomBelow(kept + 1))
}
func __tsRandomDoubleIn(_ range: Range<Double>) -> Double {
    return __tsRandomDouble(range.lowerBound, range.upperBound, false)
}
func __tsRandomDoubleIn(_ range: ClosedRange<Double>) -> Double {
    return __tsRandomDouble(range.lowerBound, range.upperBound, true)
}
func __tsRandomFloatIn(_ range: Range<Float>) -> Float {
    let r = Float(__tsRandomDouble(Double(range.lowerBound), Double(range.upperBound), false))
    return r < range.upperBound ? r : range.lowerBound
}
func __tsRandomFloatIn(_ range: ClosedRange<Float>) -> Float {
    return Float(__tsRandomDouble(Double(range.lowerBound), Double(range.upperBound), true))
}
// `xs[from..<upTo].sort()`
func __tsPartBounds(_ count: Int, _ from: Int, _ upTo: Int?, _ through: Int?) -> Range<Int> {
    let end = upTo ?? through.map { $0 + 1 } ?? count
    precondition(from >= 0 && from <= end && end <= count, "Array index is out of range")
    return from..<end
}
func __tsPutPart<T>(_ xs: inout [T], _ from: Int, _ part: [T]) {
    for i in 0..<part.count {
        xs[from + i] = part[i]
    }
}
func __Array___sortPart<T: Comparable>(_ xs: inout [T], from: Int = 0, upTo: Int? = nil, through: Int? = nil) {
    let r = __tsPartBounds(xs.count, from, upTo, through)
    var part = Array(xs[r.lowerBound..<r.upperBound])
    part.sort()
    __tsPutPart(&xs, r.lowerBound, part)
}
func __Array___sortPart<T>(
    _ xs: inout [T], from: Int = 0, upTo: Int? = nil, through: Int? = nil, by isBefore: (T, T) throws -> Bool
) rethrows {
    let r = __tsPartBounds(xs.count, from, upTo, through)
    var part = Array(xs[r.lowerBound..<r.upperBound])
    try part.sort(by: isBefore)
    __tsPutPart(&xs, r.lowerBound, part)
}
func __Array___reversePart<T>(_ xs: inout [T], from: Int = 0, upTo: Int? = nil, through: Int? = nil) {
    let r = __tsPartBounds(xs.count, from, upTo, through)
    var i = r.lowerBound
    var j = r.upperBound - 1
    while i < j {
        xs.swapAt(i, j)
        i += 1
        j -= 1
    }
}
func __Array___shufflePart<T>(_ xs: inout [T], from: Int = 0, upTo: Int? = nil, through: Int? = nil) {
    let r = __tsPartBounds(xs.count, from, upTo, through)
    var part = Array(xs[r.lowerBound..<r.upperBound])
    part.shuffle()
    __tsPutPart(&xs, r.lowerBound, part)
}
// `Bool("true")`
func __Bool_init(_ text: String) -> Bool? {
    return text == "true" ? true : text == "false" ? false : nil
}
func __Bool_init(_ x: Bool) -> Bool {
    return x
}
func __Character_get_utf8(_ c: Character) -> [UInt8] {
    return String(c).utf8
}
func __Character_get_utf16(_ c: Character) -> [UInt16] {
    return __String_get_utf16(String(c))
}
