// `Mirror` and `dump`: the parts of any value.
//
// What the parts of a value are, only the compiler knows: `__mirrorOf(x)` is a
// call of a function that it writes for the type of `x` (`mirrors.rs`,
// `selfhost/mirrors.swift`).

protocol CustomReflectable {
    var customMirror: Mirror { get }
}

struct Mirror: CustomStringConvertible, CustomReflectable {
    enum DisplayStyle {
        case `struct`, `class`, `enum`, tuple, optional, collection, dictionary, `set`
    }
    enum AncestorRepresentation {
        case generated, suppressed
    }
    typealias Child = (label: String?, value: Any)
    typealias Children = [(label: String?, value: Any)]

    let children: [(label: String?, value: Any)]
    let displayStyle: Mirror.DisplayStyle?
    let subjectType: Any.Type
    // The superclass's, if there is one.
    let __above: [Mirror]
    // Whether the value describes itself.
    let __describes: Bool
    // The name of an enum's case.
    let __case: String

    init(
        __parts: [(label: String?, value: Any)], _ style: Mirror.DisplayStyle?, _ type: Any.Type, _ above: [Mirror],
        _ describes: Bool, _ name: String
    ) {
        children = __parts
        displayStyle = style
        subjectType = type
        __above = above
        __describes = describes
        __case = name
    }
    init(reflecting subject: Any) {
        self = __mirrorOf(subject)
    }
    init(
        _ subject: Any, children: KeyValuePairs<String, Any>, displayStyle: Mirror.DisplayStyle? = nil,
        ancestorRepresentation: Mirror.AncestorRepresentation = .generated
    ) {
        var parts: [(label: String?, value: Any)] = []
        for (name, value) in children {
            parts.append(__mirrorPart(name, value))
        }
        self.init(__parts: parts, displayStyle, type(of: subject), [], true, "")
    }
    init(
        _ subject: Any, children: [(label: String?, value: Any)], displayStyle: Mirror.DisplayStyle? = nil,
        ancestorRepresentation: Mirror.AncestorRepresentation = .generated
    ) {
        self.init(__parts: children, displayStyle, type(of: subject), [], true, "")
    }
    init<C: Collection>(
        _ subject: Any, unlabeledChildren: C, displayStyle: Mirror.DisplayStyle? = nil,
        ancestorRepresentation: Mirror.AncestorRepresentation = .generated
    ) {
        var parts: [(label: String?, value: Any)] = []
        for value in unlabeledChildren {
            parts.append(__mirrorPart(nil, value))
        }
        self.init(__parts: parts, displayStyle, type(of: subject), [], true, "")
    }

    // Of a value that makes its own mirror, and may describe itself.
    func __made(_ describes: Bool) -> Mirror {
        return Mirror(__parts: children, displayStyle, subjectType, __above, describes, __case)
    }
    var superclassMirror: Mirror? { __above.first }
    var description: String { "Mirror for \(subjectType)" }
    var customMirror: Mirror { Mirror(__parts: [], .struct, Mirror.self, [], true, "") }

    // Each step is the name of a part, or how many stand before it.
    func descendant(_ first: Any, _ rest: Any...) -> Any? {
        var from = self
        var found: Any? = nil
        for step in [first] + rest {
            var next: Any? = nil
            if let name = step as? String {
                for c in from.children where c.label == name {
                    next = c.value
                    break
                }
            } else if let n = step as? Int, n >= 0 && n < from.children.count {
                next = from.children[n].value
            }
            guard let value = next else {
                return nil
            }
            from = Mirror(reflecting: value)
            found = value
        }
        return found
    }
}

func __mirrorPart(_ label: String?, _ value: Any) -> (label: String?, value: Any) {
    return (label: label, value: value)
}

// What stands for a value in what `dump` writes.
func __dumpText(_ value: Any, _ m: Mirror) -> String {
    let n = m.children.count
    if let style = m.displayStyle {
        switch style {
        case .tuple: return n == 1 ? "(1 element)" : "(\(n) elements)"
        case .collection: return n == 1 ? "1 element" : "\(n) elements"
        case .dictionary: return n == 1 ? "1 key/value pair" : "\(n) key/value pairs"
        case .set: return n == 1 ? "1 member" : "\(n) members"
        case .struct, .class:
            if !m.__describes {
                return String(reflecting: m.subjectType)
            }
        case .enum:
            if !m.__describes {
                return String(reflecting: m.subjectType) + "." + m.__case
            }
        default: break
        }
    }
    return String(reflecting: value)
}

struct __Dump {
    var out = ""
    var left: Int
    // The objects so far.
    var seen: [ObjectIdentifier: Int] = [:]

    mutating func space(_ n: Int) {
        for _ in 0..<n {
            out += " "
        }
    }
    mutating func value(_ x: Any, _ name: String?, _ indent: Int, _ depth: Int) {
        if left <= 0 {
            return
        }
        left -= 1
        space(indent)
        let m = Mirror(reflecting: x)
        out += m.children.count == 0 ? "- " : depth <= 0 ? "▹ " : "▿ "
        if let name {
            out += name + ": "
        }
        out += __dumpText(x, m)
        if let style = m.displayStyle, style == .class, let object = x as? AnyObject {
            let id = ObjectIdentifier(object)
            if let n = seen[id] {
                out += " #\(n)\n"
                return
            }
            let n = seen.count
            seen[id] = n
            out += " #\(n)"
        }
        out += "\n"
        parts(m, indent, depth)
    }
    mutating func parts(_ m: Mirror, _ indent: Int, _ depth: Int) {
        if depth <= 0 {
            return
        }
        if let up = m.superclassMirror {
            above(up, indent + 2, depth - 1)
        }
        let n = m.children.count
        for i in 0..<n {
            if left <= 0 {
                space(indent + 4)
                out += "(\(n - i)" + (i > 0 ? " more" : "") + (n - i == 1 ? " child)\n" : " children)\n")
                return
            }
            let c = m.children[i]
            value(c.value, c.label, indent + 2, depth - 1)
        }
    }
    mutating func above(_ m: Mirror, _ indent: Int, _ depth: Int) {
        if left <= 0 {
            return
        }
        left -= 1
        space(indent)
        out += m.children.count == 0 ? "- " : depth <= 0 ? "▹ " : "▿ "
        out += "super: " + String(reflecting: m.subjectType) + "\n"
        parts(m, indent, depth)
    }
}

@discardableResult
func dump<T>(_ value: T, name: String? = nil, indent: Int = 0, maxDepth: Int = Int.max, maxItems: Int = Int.max) -> T {
    var d = __Dump(left: maxItems)
    d.value(value, name, indent, maxDepth)
    print(d.out, terminator: "")
    return value
}

@discardableResult
func dump<T, S: TextOutputStream>(
    _ value: T, to target: inout S, name: String? = nil, indent: Int = 0, maxDepth: Int = Int.max, maxItems: Int = Int.max
) -> T {
    var d = __Dump(left: maxItems)
    d.value(value, name, indent, maxDepth)
    target.write(d.out)
    return value
}
