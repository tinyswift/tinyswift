// `MemoryLayout<T>`: how Swift lays out a `T` on 64-bit systems, as in
// src/sema/memory_layout.rs. Its members are the library's
// (src/sema/more.swift), which call functions such as `__tsLayoutSize()`: the
// numbers for the type parameter `T` there. Those of `__tsRawSize()` are for
// memory that src/sema/buffers.swift reads and writes.

// The size, alignment and number of bit patterns that no value has (-1:
// unknown), which tell how big an optional is.
struct MemoryShape {
    var size: Int
    var alignment: Int
    var spare: Int

    static func words(_ n: Int, _ spare: Int) -> MemoryShape {
        return MemoryShape(size: 8 * n, alignment: 8, spare: spare)
    }

    var stride: Int {
        return max(1, (size + alignment - 1) / alignment * alignment)
    }
}

// As many as an optional ever needs here.
let manySpare = 1048576

// Library structs whose stored properties are those of Swift's.
let structsLikeSwift = [
    "Range", "ClosedRange", "ContiguousArray", "UnsafeBufferPointer", "UnsafeMutableBufferPointer",
    "UnsafeRawBufferPointer", "UnsafeMutableRawBufferPointer", "Set",
]

extension Checker {
    // `outer` are the types that `t` is part of, which cannot be part of it.
    func memoryShape(_ t: Ty, _ outer: [String] = []) -> MemoryShape? {
        if let inner = optionalInner(t) {
            guard var l = memoryShape(inner, outer), l.spare >= 0 else {
                return nil
            }
            if l.spare == 0 {
                l.size += 1
            }
            l.spare -= 1
            return l
        }
        switch t {
        case .tuple(_, let elems):
            return memoryShape(of: elems, outer)
        case .void:
            return MemoryShape(size: 0, alignment: 1, spare: 0)
        case .bool:
            return MemoryShape(size: 1, alignment: 1, spare: 254)
        case .double:
            return MemoryShape.words(1, 0)
        case .string, .character, .function:
            return MemoryShape.words(2, manySpare)
        case .array, .dict:
            return MemoryShape.words(1, manySpare)
        case .pointer:
            return MemoryShape.words(1, 1)
        case .named(let n):
            if isStandIn(n) {
                return MemoryShape.words(1, 0)
            }
            guard let info = structs[n] else {
                return nil
            }
            if info.isClass {
                return MemoryShape.words(1, manySpare)
            }
            if info.isEnum {
                if info.cases.count > 256 || info.cases.contains(where: { !$0.payload.isEmpty }) {
                    return nil
                }
                if info.cases.count < 2 {
                    return MemoryShape(size: 0, alignment: 1, spare: 0)
                }
                return MemoryShape(size: 1, alignment: 1, spare: 256 - info.cases.count)
            }
            let generic = n.contains("<") ? genericBase(n) : n
            if isLibraryType(generic) {
                if generic == "Set" {
                    return MemoryShape.words(1, manySpare)
                }
                if !structsLikeSwift.contains(generic) {
                    return nil
                }
            }
            if outer.contains(n) {
                return nil
            }
            var parts: [Ty] = []
            for f in info.fields {
                guard let ft = f.ty else {
                    return nil
                }
                parts.append(ft)
            }
            return memoryShape(of: parts, outer + [n])
        default:
            if same(t, .sized("Float")) {
                return MemoryShape(size: 4, alignment: 4, spare: 0)
            }
            guard let info = intInfo(t) else {
                return nil
            }
            return MemoryShape(size: info.0 / 8, alignment: info.0 / 8, spare: 0)
        }
    }

    // The layout of a struct or tuple of `parts`.
    func memoryShape(of parts: [Ty], _ outer: [String]) -> MemoryShape? {
        var all = MemoryShape(size: 0, alignment: 1, spare: 0)
        for t in parts {
            guard let l = memoryShape(t, outer) else {
                return nil
            }
            all.size = (all.size + l.alignment - 1) / l.alignment * l.alignment + l.size
            all.alignment = max(all.alignment, l.alignment)
            all.spare = all.spare < 0 || l.spare < 0 ? -1 : max(all.spare, l.spare)
        }
        return all
    }

    // The number that `__tsLayoutSize()` and its like stand for (nil: `name`
    // is none of them).
    func layoutNumber(_ name: String, _ e: Expr) throws -> Int? {
        let raw = name.hasPrefix("__tsRaw")
        guard raw || name.hasPrefix("__tsLayout"), let t = typeParams["T"] else {
            return nil
        }
        let what = String(Array(name)[(raw ? 7 : 10)...])
        guard ["Size", "Stride", "StrideOrZero", "Alignment"].contains(what) else {
            return nil
        }
        var standsIn = false
        if case .named(let n) = t {
            standsIn = isStandIn(n)
        }
        var known: MemoryShape? = nil
        if !raw || standsIn {
            known = memoryShape(t)
        } else if let l = rawLayout(t) {
            known = MemoryShape(size: l.size, alignment: l.alignment, spare: 0)
        }
        guard let l = known else {
            if what == "StrideOrZero" {
                return 0
            }
            try checkContainment()
            throw CheckError(
                message: "\(raw ? "raw memory" : "the memory layout") of '\(display(t))' values is not supported yet",
                at: e.at, end: e.end)
        }
        return what == "Size" ? l.size : what.hasPrefix("Stride") ? l.stride : l.alignment
    }
}
