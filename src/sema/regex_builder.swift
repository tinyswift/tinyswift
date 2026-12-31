// RegexBuilder, for programs that import it: regular expressions made of
// parts. What a part gives, `(Substring, A, B)`, has its text and what it
// captured. A `__RegexTypes<A, B>` names what comes of putting parts
// together:
//
//     Joined          the text, and the captures of both
//     JoinedOptional  the same, where those of `B` may be missing
//     Optionals       the text, and the captures of `A`, which may be missing
//     Captured        the text, `A`, and the captures of `B`
//     Whole           what `A` gives without its captures
//
// `__tsRegexTuple(w, x, y)` is a value of these: `w` and the captures of `x`
// and `y`, optionals of what the parts gave. (`value: v` stands for `v`, and
// `whole: x` for what `x` gave without its captures.)
struct __RegexTypes<A, B> {}

// The groups of a part in an expression: one more, which is its whole, if it
// captures something.
func __regexNames<Output>(_ part: __RegexPart<Output>) -> [String] {
    return part.names.count == 1 ? [] : part.names
}
func __regexGroup<Output>(_ part: __RegexPart<Output>, _ k: Int, _ flags: Int) -> __RegexNode {
    let inside = __RegexNode(14, [part.tree(flags)])
    inside.a = k
    let group = __RegexNode(8, [inside])
    group.a = k
    return group
}
func __regexTree<Output>(_ part: __RegexPart<Output>, _ k: Int, _ flags: Int) -> __RegexNode {
    return part.names.count == 1 ? part.tree(flags) : __regexGroup(part, k, flags)
}
// What a part gave whose whole is the group `k`: nothing if it captures
// nothing, or did not match.
func __regexOutput<Output>(_ part: __RegexPart<Output>, _ groups: __RegexGroups, _ k: Int) throws -> Output? {
    if part.names.count == 1 || groups[k] == nil {
        return nil
    }
    return try part.output(groups.inside(k, part.names))
}
func __regexMade<Output>(
    names: [String], make: @escaping (Int) -> __RegexNode, output: @escaping (__RegexGroups) throws -> Output
) -> Regex<Output> {
    return Regex<Output>(__part: __RegexPart<Output>(names: names, make: make, output: output))
}
func __regexText(_ text: String) -> Regex<Substring> {
    return __regexMade(
        names: [""],
        make: { flags in
            let reader = __RegexReader("", flags)
            return __RegexNode(5, text.map { reader.literal($0) })
        }, output: { groups in groups[0]! }
    )
}
extension String: RegexComponent {
    typealias RegexOutput = Substring
    var regex: Regex<Substring> { __regexText(self) }
}
extension Substring: RegexComponent {
    typealias RegexOutput = Substring
    var regex: Regex<Substring> { __regexText(String(self)) }
}
extension Character: RegexComponent {
    typealias RegexOutput = Substring
    var regex: Regex<Substring> { __regexText(String(self)) }
}

enum RegexComponentBuilder {
    static func buildBlock() -> Regex<Substring> {
        return __regexText("")
    }
    static func buildPartialBlock<R: RegexComponent>(first: R) -> Regex<R.RegexOutput> {
        return first.regex
    }
    static func buildPartialBlock<R: RegexComponent, S: RegexComponent>(
        accumulated: R, next: S
    ) -> Regex<__RegexTypes<R.RegexOutput, S.RegexOutput>.Joined> {
        let a = accumulated.__part
        let b = next.__part
        let first = __regexNames(a)
        let k = 1 + first.count
        return __regexMade(
            names: [""] + first + __regexNames(b),
            make: { flags in __RegexNode(5, [__regexTree(a, 1, flags), __regexTree(b, k, flags)]) },
            output: { (groups: __RegexGroups) throws -> __RegexTypes<R.RegexOutput, S.RegexOutput>.Joined in
                let x = try __regexOutput(a, groups, 1)
                let y = try __regexOutput(b, groups, k)
                return __tsRegexTuple(groups[0]!, x, y)
            }
        )
    }
}
enum AlternationBuilder {
    static func buildPartialBlock<R: RegexComponent>(
        first: R
    ) -> Regex<__RegexTypes<R.RegexOutput, Void>.Optionals> {
        return __regexMaybe(first.__part, { _, part in part })
    }
    static func buildPartialBlock<R: RegexComponent, S: RegexComponent>(
        accumulated: R, next: S
    ) -> Regex<__RegexTypes<R.RegexOutput, S.RegexOutput>.JoinedOptional> {
        let a = accumulated.__part
        let b = next.__part
        let first = __regexNames(a)
        let k = 1 + first.count
        return __regexMade(
            names: [""] + first + __regexNames(b),
            make: { flags in __RegexNode(6, [__regexTree(a, 1, flags), __regexTree(b, k, flags)]) },
            output: { (groups: __RegexGroups) throws -> __RegexTypes<R.RegexOutput, S.RegexOutput>.JoinedOptional in
                let x = try __regexOutput(a, groups, 1)
                let y = try __regexOutput(b, groups, k)
                return __tsRegexTuple(groups[0]!, x, y)
            }
        )
    }
}
// What `wrap` makes of a part, which then may give its captures or not.
func __regexMaybe<Output>(
    _ part: __RegexPart<Output>, _ wrap: @escaping (Int, __RegexNode) -> __RegexNode
) -> Regex<__RegexTypes<Output, Void>.Optionals> {
    return __regexMade(
        names: [""] + __regexNames(part), make: { flags in wrap(flags, __regexTree(part, 1, flags)) },
        output: { (groups: __RegexGroups) throws -> __RegexTypes<Output, Void>.Optionals in
            let x = try __regexOutput(part, groups, 1)
            return __tsRegexTuple(groups[0]!, x)
        }
    )
}
// The same for what always gives its captures.
func __regexAlways<Output>(
    _ part: __RegexPart<Output>, _ wrap: @escaping (Int, __RegexNode) -> __RegexNode
) -> Regex<__RegexTypes<Substring, Output>.Joined> {
    return __regexMade(
        names: [""] + __regexNames(part), make: { flags in wrap(flags, __regexTree(part, 1, flags)) },
        output: { (groups: __RegexGroups) throws -> __RegexTypes<Substring, Output>.Joined in
            let x = try __regexOutput(part, groups, 1)
            return __tsRegexTuple(groups[0]!, x)
        }
    )
}
struct RegexRepetitionBehavior: Hashable, Sendable {
    let __way: Int
    static let eager = RegexRepetitionBehavior(__way: 0)
    static let reluctant = RegexRepetitionBehavior(__way: 1)
    static let possessive = RegexRepetitionBehavior(__way: 2)
}
func __regexTimes(_ least: Int, _ most: Int, _ behavior: RegexRepetitionBehavior?) -> (Int, __RegexNode) -> __RegexNode {
    precondition(least >= 0 && (most < 0 || most >= least), "Cannot specify a negative count")
    return { flags, part in
        let node = __RegexNode(7, [part])
        node.a = least
        node.b = most
        node.way = behavior?.__way ?? (flags >> 7) & 3
        return node
    }
}
// The counts of a range: `2...`, `..<5`, `1...3`.
func __regexCounts<C: RangeExpression>(_ counts: C) -> (Int, Int) where C.Bound == Int {
    let all = counts.relative(to: 0..<(Int.max - 1))
    return (all.lowerBound, all.upperBound == Int.max - 1 ? -1 : all.upperBound - 1)
}

// Checked once for what is written `Capture { ... }`, which the compiler makes
// `Capture(__regexContent { ... })` of, so that choosing the function to call
// does not check the parts again and again.
func __regexContent<R: RegexComponent>(_ content: () -> R) -> R {
    return content()
}
// `Regex { ... }`
func __RegexOf<R: RegexComponent>(_ content: R) -> Regex<R.RegexOutput> {
    return content.regex
}
func One<R: RegexComponent>(_ part: R) -> Regex<R.RegexOutput> {
    return part.regex
}
func One(_ part: CharacterClass) -> Regex<Substring> {
    return part.regex
}
func OneOrMore<R: RegexComponent>(
    _ part: R
) -> Regex<__RegexTypes<Substring, R.RegexOutput>.Joined> {
    return __regexAlways(part.__part, __regexTimes(1, -1, nil))
}
func OneOrMore<R: RegexComponent>(
    _ part: R, _ behavior: RegexRepetitionBehavior
) -> Regex<__RegexTypes<Substring, R.RegexOutput>.Joined> {
    return __regexAlways(part.__part, __regexTimes(1, -1, behavior))
}
func OneOrMore(_ part: CharacterClass) -> Regex<Substring> {
    return __regexAlways(part.__part, __regexTimes(1, -1, nil))
}
func OneOrMore(_ part: CharacterClass, _ behavior: RegexRepetitionBehavior) -> Regex<Substring> {
    return __regexAlways(part.__part, __regexTimes(1, -1, behavior))
}
func OneOrMore<R: RegexComponent>(
    _ behavior: RegexRepetitionBehavior, _ content: R
) -> Regex<__RegexTypes<Substring, R.RegexOutput>.Joined> {
    return __regexAlways(content.__part, __regexTimes(1, -1, behavior))
}
func ZeroOrMore<R: RegexComponent>(
    _ part: R
) -> Regex<__RegexTypes<R.RegexOutput, Void>.Optionals> {
    return __regexMaybe(part.__part, __regexTimes(0, -1, nil))
}
func ZeroOrMore<R: RegexComponent>(
    _ part: R, _ behavior: RegexRepetitionBehavior
) -> Regex<__RegexTypes<R.RegexOutput, Void>.Optionals> {
    return __regexMaybe(part.__part, __regexTimes(0, -1, behavior))
}
func ZeroOrMore(_ part: CharacterClass) -> Regex<Substring> {
    return __regexMaybe(part.__part, __regexTimes(0, -1, nil))
}
func ZeroOrMore(_ part: CharacterClass, _ behavior: RegexRepetitionBehavior) -> Regex<Substring> {
    return __regexMaybe(part.__part, __regexTimes(0, -1, behavior))
}
func ZeroOrMore<R: RegexComponent>(
    _ behavior: RegexRepetitionBehavior, _ content: R
) -> Regex<__RegexTypes<R.RegexOutput, Void>.Optionals> {
    return __regexMaybe(content.__part, __regexTimes(0, -1, behavior))
}
func Optionally<R: RegexComponent>(
    _ part: R
) -> Regex<__RegexTypes<R.RegexOutput, Void>.Optionals> {
    return __regexMaybe(part.__part, __regexTimes(0, 1, nil))
}
func Optionally<R: RegexComponent>(
    _ part: R, _ behavior: RegexRepetitionBehavior
) -> Regex<__RegexTypes<R.RegexOutput, Void>.Optionals> {
    return __regexMaybe(part.__part, __regexTimes(0, 1, behavior))
}
func Optionally(_ part: CharacterClass) -> Regex<Substring> {
    return __regexMaybe(part.__part, __regexTimes(0, 1, nil))
}
func Optionally(_ part: CharacterClass, _ behavior: RegexRepetitionBehavior) -> Regex<Substring> {
    return __regexMaybe(part.__part, __regexTimes(0, 1, behavior))
}
func Optionally<R: RegexComponent>(
    _ behavior: RegexRepetitionBehavior, _ content: R
) -> Regex<__RegexTypes<R.RegexOutput, Void>.Optionals> {
    return __regexMaybe(content.__part, __regexTimes(0, 1, behavior))
}
func Repeat<R: RegexComponent>(_ part: R, count: Int) -> Regex<__RegexTypes<R.RegexOutput, Void>.Optionals> {
    return __regexMaybe(part.__part, __regexTimes(count, count, nil))
}
func Repeat(_ part: CharacterClass, count: Int) -> Regex<Substring> {
    return __regexMaybe(part.__part, __regexTimes(count, count, nil))
}
func Repeat<R: RegexComponent>(
    count: Int, _ content: R
) -> Regex<__RegexTypes<R.RegexOutput, Void>.Optionals> {
    return __regexMaybe(content.__part, __regexTimes(count, count, nil))
}
func Repeat<R: RegexComponent, C: RangeExpression>(
    _ part: R, _ counts: C
) -> Regex<__RegexTypes<R.RegexOutput, Void>.Optionals> where C.Bound == Int {
    let (least, most) = __regexCounts(counts)
    return __regexMaybe(part.__part, __regexTimes(least, most, nil))
}
func Repeat<R: RegexComponent, C: RangeExpression>(
    _ part: R, _ counts: C, _ behavior: RegexRepetitionBehavior
) -> Regex<__RegexTypes<R.RegexOutput, Void>.Optionals> where C.Bound == Int {
    let (least, most) = __regexCounts(counts)
    return __regexMaybe(part.__part, __regexTimes(least, most, behavior))
}
func Repeat<C: RangeExpression>(
    _ part: CharacterClass, _ counts: C
) -> Regex<Substring> where C.Bound == Int {
    let (least, most) = __regexCounts(counts)
    return __regexMaybe(part.__part, __regexTimes(least, most, nil))
}
func Repeat<C: RangeExpression>(
    _ part: CharacterClass, _ counts: C, _ behavior: RegexRepetitionBehavior
) -> Regex<Substring> where C.Bound == Int {
    let (least, most) = __regexCounts(counts)
    return __regexMaybe(part.__part, __regexTimes(least, most, behavior))
}
func Repeat<R: RegexComponent, C: RangeExpression>(
    _ counts: C, _ content: R
) -> Regex<__RegexTypes<R.RegexOutput, Void>.Optionals> where C.Bound == Int {
    let (least, most) = __regexCounts(counts)
    return __regexMaybe(content.__part, __regexTimes(least, most, nil))
}
func Repeat<R: RegexComponent, C: RangeExpression>(
    _ counts: C, _ behavior: RegexRepetitionBehavior, _ content: R
) -> Regex<__RegexTypes<R.RegexOutput, Void>.Optionals> where C.Bound == Int {
    let (least, most) = __regexCounts(counts)
    return __regexMaybe(content.__part, __regexTimes(least, most, behavior))
}
func ChoiceOf<R: RegexComponent>(_ content: R) -> Regex<R.RegexOutput> {
    return content.regex
}
func Local<R: RegexComponent>(_ part: R) -> Regex<__RegexTypes<Substring, R.RegexOutput>.Joined> {
    return __regexAlways(part.__part, { _, node in __RegexNode(13, [node]) })
}
func Lookahead<R: RegexComponent>(_ part: R) -> Regex<__RegexTypes<Substring, R.RegexOutput>.Joined> {
    return __regexAlways(part.__part, { _, node in __RegexNode(11, [node]) })
}
func NegativeLookahead<R: RegexComponent>(_ part: R) -> Regex<Substring> {
    let inside = part.__part
    return __regexMade(
        names: [""] + __regexNames(inside), make: { flags in __RegexNode(12, [__regexTree(inside, 1, flags)]) },
        output: { groups in groups[0]! }
    )
}

// What a program captures.
final class __RegexReference<Value> {
    // What the group gives that is the first one of these.
    var read: ((__RegexGroups) throws -> Value)? = nil
    init() {}
}
struct Reference<Capture>: RegexComponent {
    let __box: __RegexReference<Capture>
    init(_ captureType: Capture.Type) {
        __box = __RegexReference<Capture>()
    }
    init() {
        __box = __RegexReference<Capture>()
    }
    var __name: Int { __tsObjectBits(__box) }
    var regex: Regex<Substring> {
        let box = self
        return __regexMade(
            names: [""],
            make: { flags in
                let node = __RegexNode(16)
                node.a = box.__name
                node.flags = flags
                return node
            }, output: { groups in groups[0]! }
        )
    }
}
extension Regex.Match {
    subscript<Capture>(_ reference: Reference<Capture>) -> Capture {
        guard let k = __groups.__named[reference.__name], let read = reference.__box.read else {
            fatalError("the reference captures nothing in this regular expression")
        }
        return try! read(__groups.inside(k, __groups.__names))
    }
}
func __regexCapture<Output>(
    _ part: __RegexPart<Output>, _ name: Int
) -> Regex<__RegexTypes<__RegexTypes<Output, Void>.Whole, Output>.Captured> {
    return __regexMade(
        names: [""] + part.names,
        make: { flags in
            let node = __regexGroup(part, 1, flags)
            node.name = name
            return node
        },
        output: { (groups: __RegexGroups) throws -> __RegexTypes<__RegexTypes<Output, Void>.Whole, Output>.Captured in
            let x = Optional(try part.output(groups.inside(1, part.names)))
            return __tsRegexTuple(groups[0]!, whole: x, x)
        }
    )
}
func __regexTransformed<Output, Value>(
    _ part: __RegexPart<Output>, _ name: Int, _ check: Bool,
    _ transform: @escaping (__RegexTypes<Output, Void>.Whole) throws -> Value?
) -> Regex<__RegexTypes<Value, Output>.Captured> {
    return __regexMade(
        names: [""] + part.names,
        make: { flags in
            let node = __regexGroup(part, 1, flags)
            node.name = name
            if !check {
                return node
            }
            let checked = __RegexNode(15, [node])
            checked.check = { groups in
                let x = Optional(try part.output(groups.inside(1, part.names)))
                if let _ = try transform(__tsRegexTuple(whole: x)) {
                    return true
                }
                return false
            }
            return checked
        },
        output: { (groups: __RegexGroups) throws -> __RegexTypes<Value, Output>.Captured in
            let x = Optional(try part.output(groups.inside(1, part.names)))
            let value = try transform(__tsRegexTuple(whole: x))!
            return __tsRegexTuple(groups[0]!, value: value, x)
        }
    )
}
func __regexNamed<Output>(
    _ part: __RegexPart<Output>, _ reference: Reference<__RegexTypes<Output, Void>.Whole>
) -> Regex<__RegexTypes<__RegexTypes<Output, Void>.Whole, Output>.Captured> {
    reference.__box.read = { groups in
        let x = Optional(try part.output(groups.inside(0, part.names)))
        return __tsRegexTuple(whole: x)
    }
    return __regexCapture(part, reference.__name)
}
func __regexNamedValue<Output, Value>(
    _ part: __RegexPart<Output>, _ reference: Reference<Value>, _ check: Bool,
    _ transform: @escaping (__RegexTypes<Output, Void>.Whole) throws -> Value?
) -> Regex<__RegexTypes<Value, Output>.Captured> {
    reference.__box.read = { groups in
        let x = Optional(try part.output(groups.inside(0, part.names)))
        return try transform(__tsRegexTuple(whole: x))!
    }
    return __regexTransformed(part, reference.__name, check, transform)
}
func Capture<R: RegexComponent>(
    _ part: R
) -> Regex<__RegexTypes<__RegexTypes<R.RegexOutput, Void>.Whole, R.RegexOutput>.Captured> {
    return __regexCapture(part.__part, 0)
}
func Capture(_ part: CharacterClass) -> Regex<(Substring, Substring)> {
    return __regexCapture(part.__part, 0)
}
func Capture<R: RegexComponent>(
    _ part: R, as reference: Reference<__RegexTypes<R.RegexOutput, Void>.Whole>
) -> Regex<__RegexTypes<__RegexTypes<R.RegexOutput, Void>.Whole, R.RegexOutput>.Captured> {
    return __regexNamed(part.__part, reference)
}
func Capture<R: RegexComponent>(
    as reference: Reference<__RegexTypes<R.RegexOutput, Void>.Whole>, _ content: R
) -> Regex<__RegexTypes<__RegexTypes<R.RegexOutput, Void>.Whole, R.RegexOutput>.Captured> {
    return __regexNamed(content.__part, reference)
}
func Capture<R: RegexComponent, Value>(
    _ part: R, transform: @escaping (__RegexTypes<R.RegexOutput, Void>.Whole) throws -> Value
) -> Regex<__RegexTypes<Value, R.RegexOutput>.Captured> {
    return __regexTransformed(part.__part, 0, false, { x in try transform(x) })
}
func Capture<R: RegexComponent, Value>(
    as reference: Reference<Value>, _ content: R,
    transform: @escaping (__RegexTypes<R.RegexOutput, Void>.Whole) throws -> Value
) -> Regex<__RegexTypes<Value, R.RegexOutput>.Captured> {
    return __regexNamedValue(content.__part, reference, false, { x in try transform(x) })
}
func TryCapture<R: RegexComponent, Value>(
    _ part: R, transform: @escaping (__RegexTypes<R.RegexOutput, Void>.Whole) throws -> Value?
) -> Regex<__RegexTypes<Value, R.RegexOutput>.Captured> {
    return __regexTransformed(part.__part, 0, true, transform)
}
func TryCapture<R: RegexComponent, Value>(
    as reference: Reference<Value>, _ content: R,
    transform: @escaping (__RegexTypes<R.RegexOutput, Void>.Whole) throws -> Value?
) -> Regex<__RegexTypes<Value, R.RegexOutput>.Captured> {
    return __regexNamedValue(content.__part, reference, true, transform)
}

struct Anchor: RegexComponent {
    let __kind: Int
    var __inverted = false
    static let startOfSubject = Anchor(__kind: 1)
    static let endOfSubject = Anchor(__kind: 2)
    static let startOfLine = Anchor(__kind: 3)
    static let endOfLine = Anchor(__kind: 4)
    static let wordBoundary = Anchor(__kind: 5)
    static let endOfSubjectBeforeNewline = Anchor(__kind: 7)
    static let firstMatchingPositionInSubject = Anchor(__kind: 8)
    static let textSegmentBoundary = Anchor(__kind: 9)
    var inverted: Anchor { Anchor(__kind: __kind, __inverted: !__inverted) }
    var regex: Regex<Substring> {
        let anchor = self
        return __regexMade(
            names: [""],
            make: { _ in
                let node = __RegexNode(9)
                node.a = anchor.__kind
                return anchor.__inverted ? __RegexNode(12, [node]) : node
            }, output: { groups in groups[0]! }
        )
    }
}
struct CharacterClass: RegexComponent {
    let __make: (Int) -> __RegexSet
    init(__make: @escaping (Int) -> __RegexSet) {
        self.__make = __make
    }
    init(__kind: Int, __inverted: Bool = false) {
        __make = { flags in
            let set = __RegexSet(flags & ~1)
            set.kinds.append(__kind)
            set.inverted = __inverted
            set.finish()
            return set
        }
    }
    init(_ parts: CharacterClass...) {
        __make = { flags in
            let set = __RegexSet(0)
            for part in parts {
                set.inside.append(part.__make(flags))
            }
            set.finish()
            return set
        }
    }
    static var any: CharacterClass { CharacterClass(__kind: 12) }
    static var anyGraphemeCluster: CharacterClass { CharacterClass(__kind: 12) }
    static var anyNonNewline: CharacterClass { CharacterClass(__kind: 5, __inverted: true) }
    static var digit: CharacterClass { CharacterClass(__kind: 1) }
    static var hexDigit: CharacterClass { CharacterClass(__kind: 14) }
    static var horizontalWhitespace: CharacterClass { CharacterClass(__kind: 4) }
    static var newlineSequence: CharacterClass { CharacterClass(__kind: 5) }
    static var verticalWhitespace: CharacterClass { CharacterClass(__kind: 5) }
    static var whitespace: CharacterClass { CharacterClass(__kind: 3) }
    static var word: CharacterClass { CharacterClass(__kind: 2) }
    static func anyOf(_ characters: String) -> CharacterClass {
        return CharacterClass(__make: { flags in
            let set = __RegexSet(flags)
            set.characters = Array(characters)
            set.finish()
            return set
        })
    }
    static func noneOf(_ characters: String) -> CharacterClass {
        return CharacterClass.anyOf(characters).inverted
    }
    static func __range(_ from: Character, _ to: Character) -> CharacterClass {
        return CharacterClass(__make: { flags in
            let set = __RegexSet(flags)
            for c in [from, to] {
                for u in c.unicodeScalars {
                    set.ranges.append(Int(u.value))
                    break
                }
            }
            set.finish()
            return set
        })
    }
    static func ... (from: Character, to: Character) -> CharacterClass {
        return CharacterClass.__range(from, to)
    }
    var inverted: CharacterClass {
        let make = __make
        return CharacterClass(__make: { flags in
            let set = __RegexSet(0)
            set.inside = [make(flags)]
            set.inverted = true
            set.finish()
            return set
        })
    }
    func __with(_ other: CharacterClass, _ way: Int) -> CharacterClass {
        let make = __make
        return CharacterClass(__make: { flags in
            let set = __RegexSet(0)
            set.inside = [make(flags), other.__make(flags)]
            set.way = way
            set.finish()
            return set
        })
    }
    func union(_ other: CharacterClass) -> CharacterClass { CharacterClass(self, other) }
    func intersection(_ other: CharacterClass) -> CharacterClass { __with(other, 1) }
    func subtracting(_ other: CharacterClass) -> CharacterClass { __with(other, 2) }
    func symmetricDifference(_ other: CharacterClass) -> CharacterClass { __with(other, 3) }
    var regex: Regex<Substring> {
        let make = __make
        return __regexMade(
            names: [""],
            make: { flags in
                let node = __RegexNode(4)
                node.set = make(flags)
                return node
            }, output: { groups in groups[0]! }
        )
    }
}
extension Regex {
    func repetitionBehavior(_ behavior: RegexRepetitionBehavior) -> Regex<Output> {
        return __with(128, behavior == .reluctant).__with(256, behavior == .possessive)
    }
}
// For what is not a `Regex` itself.
extension Substring {
    func firstMatch<R: RegexComponent>(of r: R) -> Regex<R.RegexOutput>.Match? {
        return r.regex.__match(Substring(self), 0)
    }
    func wholeMatch<R: RegexComponent>(of r: R) -> Regex<R.RegexOutput>.Match? {
        return r.regex.__match(Substring(self), 2)
    }
    func prefixMatch<R: RegexComponent>(of r: R) -> Regex<R.RegexOutput>.Match? {
        return r.regex.__match(Substring(self), 1)
    }
    func matches<R: RegexComponent>(of r: R) -> [Regex<R.RegexOutput>.Match] {
        return Substring(self).matches(of: r.regex)
    }
    func ranges<R: RegexComponent>(of r: R) -> [Range<__StringIndex>] {
        return Substring(self).ranges(of: r.regex)
    }
    func firstRange<R: RegexComponent>(of r: R) -> Range<__StringIndex>? {
        return r.regex.__match(Substring(self), 0)?.range
    }
    func contains<R: RegexComponent>(_ r: R) -> Bool {
        return r.regex.__match(Substring(self), 0) != nil
    }
    func starts<R: RegexComponent>(with r: R) -> Bool {
        return r.regex.__match(Substring(self), 1) != nil
    }
    func trimmingPrefix<R: RegexComponent>(_ r: R) -> Substring {
        return Substring(self).trimmingPrefix(r.regex)
    }
    func split<R: RegexComponent>(
        separator: R, maxSplits: Int = Int.max, omittingEmptySubsequences: Bool = true
    ) -> [Substring] {
        return Substring(self).split(
            separator: separator.regex, maxSplits: maxSplits, omittingEmptySubsequences: omittingEmptySubsequences)
    }
    func replacing<R: RegexComponent>(_ r: R, with new: String, maxReplacements: Int = Int.max) -> Substring {
        return Substring(self).replacing(r.regex, with: new, maxReplacements: maxReplacements)
    }
    func replacing<R: RegexComponent>(
        _ r: R, maxReplacements: Int = Int.max, with new: (Regex<R.RegexOutput>.Match) throws -> String
    ) rethrows -> Substring {
        return try Substring(self).replacing(r.regex, maxReplacements: maxReplacements, with: new)
    }
}
extension String {
    func firstMatch<R: RegexComponent>(of r: R) -> Regex<R.RegexOutput>.Match? {
        return r.regex.__match(Substring(self), 0)
    }
    func wholeMatch<R: RegexComponent>(of r: R) -> Regex<R.RegexOutput>.Match? {
        return r.regex.__match(Substring(self), 2)
    }
    func prefixMatch<R: RegexComponent>(of r: R) -> Regex<R.RegexOutput>.Match? {
        return r.regex.__match(Substring(self), 1)
    }
    func matches<R: RegexComponent>(of r: R) -> [Regex<R.RegexOutput>.Match] {
        return Substring(self).matches(of: r.regex)
    }
    func ranges<R: RegexComponent>(of r: R) -> [Range<__StringIndex>] {
        return Substring(self).ranges(of: r.regex)
    }
    func firstRange<R: RegexComponent>(of r: R) -> Range<__StringIndex>? {
        return r.regex.__match(Substring(self), 0)?.range
    }
    func contains<R: RegexComponent>(_ r: R) -> Bool {
        return r.regex.__match(Substring(self), 0) != nil
    }
    func starts<R: RegexComponent>(with r: R) -> Bool {
        return r.regex.__match(Substring(self), 1) != nil
    }
    func trimmingPrefix<R: RegexComponent>(_ r: R) -> Substring {
        return Substring(self).trimmingPrefix(r.regex)
    }
    func split<R: RegexComponent>(
        separator: R, maxSplits: Int = Int.max, omittingEmptySubsequences: Bool = true
    ) -> [Substring] {
        return Substring(self).split(
            separator: separator.regex, maxSplits: maxSplits, omittingEmptySubsequences: omittingEmptySubsequences)
    }
    func replacing<R: RegexComponent>(_ r: R, with new: String, maxReplacements: Int = Int.max) -> String {
        return Substring(self).__replacing(r.regex, maxReplacements) { _ in new }
    }
    func replacing<R: RegexComponent>(
        _ r: R, maxReplacements: Int = Int.max, with new: (Regex<R.RegexOutput>.Match) throws -> String
    ) rethrows -> String {
        return try Substring(self).__replacing(r.regex, maxReplacements, new)
    }
}
