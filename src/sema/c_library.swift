// C's functions on memory and text, for the programs that name one.

#if os(WASI)
func malloc(_ size: Int) -> UnsafeMutableRawPointer! {
    return UnsafeMutableRawPointer.allocate(byteCount: size, alignment: 16)
}
func free(_ p: UnsafeMutableRawPointer?) {
    p?.deallocate()
}
#else
@_extern(c, "malloc") func __tsCMalloc(_ size: Int) -> UnsafeMutableRawPointer?
@_extern(c, "realloc") func __tsCRealloc(_ p: UnsafeMutableRawPointer?, _ size: Int) -> UnsafeMutableRawPointer?
@_extern(c, "free") func __tsCFree(_ p: UnsafeMutableRawPointer?)
func malloc(_ size: Int) -> UnsafeMutableRawPointer! {
    return __tsCMalloc(size)
}
func realloc(_ p: UnsafeMutableRawPointer?, _ size: Int) -> UnsafeMutableRawPointer! {
    return __tsCRealloc(p, size)
}
func free(_ p: UnsafeMutableRawPointer?) {
    __tsCFree(p)
}
#endif
func calloc(_ count: Int, _ size: Int) -> UnsafeMutableRawPointer! {
    guard let p = malloc(count * size) else {
        return nil
    }
    memset(p, 0, count * size)
    return p
}
@discardableResult
func memcpy(_ to: UnsafeMutableRawPointer!, _ from: UnsafeRawPointer!, _ count: Int) -> UnsafeMutableRawPointer! {
    if count > 0 {
        to!.copyMemory(from: from!, byteCount: count)
    }
    return to
}
@discardableResult
func memmove(_ to: UnsafeMutableRawPointer!, _ from: UnsafeRawPointer!, _ count: Int) -> UnsafeMutableRawPointer! {
    return memcpy(to, from, count)
}
@discardableResult
func memset(_ p: UnsafeMutableRawPointer!, _ value: Int32, _ count: Int) -> UnsafeMutableRawPointer! {
    if count > 0 {
        let bytes = p!.assumingMemoryBound(to: UInt8.self)
        let byte = UInt8(truncatingIfNeeded: value)
        for i in 0..<count {
            bytes[i] = byte
        }
    }
    return p
}
func memcmp(_ a: UnsafeRawPointer!, _ b: UnsafeRawPointer!, _ count: Int) -> Int32 {
    if count <= 0 {
        return 0
    }
    let x = a!.assumingMemoryBound(to: UInt8.self)
    let y = b!.assumingMemoryBound(to: UInt8.self)
    for i in 0..<count where x[i] != y[i] {
        return Int32(x[i]) - Int32(y[i])
    }
    return 0
}
func strlen(_ s: UnsafePointer<Int8>) -> Int {
    var n = 0
    while s[n] != 0 {
        n += 1
    }
    return n
}
func strncmp(_ a: UnsafePointer<Int8>, _ b: UnsafePointer<Int8>, _ count: Int) -> Int32 {
    var i = 0
    while i < count {
        if a[i] != b[i] || a[i] == 0 {
            return Int32(UInt8(bitPattern: a[i])) - Int32(UInt8(bitPattern: b[i]))
        }
        i += 1
    }
    return 0
}
func strcmp(_ a: UnsafePointer<Int8>, _ b: UnsafePointer<Int8>) -> Int32 {
    return strncmp(a, b, Int.max)
}
func strdup(_ s: UnsafePointer<Int8>) -> UnsafeMutablePointer<Int8>! {
    let n = strlen(s) + 1
    guard let p = malloc(n) else {
        return nil
    }
    let out = p.assumingMemoryBound(to: Int8.self)
    for i in 0..<n {
        out[i] = s[i]
    }
    return out
}
@discardableResult
func strncpy(_ to: UnsafeMutablePointer<Int8>, _ from: UnsafePointer<Int8>, _ count: Int) -> UnsafeMutablePointer<Int8>! {
    var ended = false
    for i in 0..<max(count, 0) {
        to[i] = ended ? 0 : from[i]
        ended = ended || from[i] == 0
    }
    return to
}
@discardableResult
func strcpy(_ to: UnsafeMutablePointer<Int8>, _ from: UnsafePointer<Int8>) -> UnsafeMutablePointer<Int8>! {
    return strncpy(to, from, strlen(from) + 1)
}
@discardableResult
func strcat(_ to: UnsafeMutablePointer<Int8>, _ from: UnsafePointer<Int8>) -> UnsafeMutablePointer<Int8>! {
    strcpy(to + strlen(to), from)
    return to
}
// The number that starts a text, as C reads it.
func __tsCNumber(_ s: UnsafePointer<Int8>, _ float: Bool) -> String {
    let bytes = (0..<strlen(s)).map { UInt8(bitPattern: s[$0]) }
    var i = 0
    while i < bytes.count && (bytes[i] == 32 || (bytes[i] >= 9 && bytes[i] <= 13)) {
        i += 1
    }
    let start = i
    var end = i
    var digits = false
    var dot = false
    var power = false
    while i < bytes.count {
        let c = bytes[i]
        let sign = c == 43 || c == 45
        if c >= 48 && c <= 57 {
            digits = true
            end = i + 1
        } else if sign && (i == start || (power && (bytes[i - 1] | 32) == 101)) {
        } else if float && c == 46 && !dot && !power {
            dot = true
        } else if float && (c | 32) == 101 && digits && !power {
            power = true
        } else {
            break
        }
        i += 1
    }
    return digits ? String(decoding: Array(bytes[start..<end]), as: UTF8.self) : "0"
}
func atof(_ s: UnsafePointer<Int8>) -> Double {
    return Double(__tsCNumber(s, true)) ?? 0
}
func atol(_ s: UnsafePointer<Int8>) -> Int {
    let text = __tsCNumber(s, false)
    return Int(text) ?? (text.hasPrefix("-") ? Int.min : Int.max)
}
func atoi(_ s: UnsafePointer<Int8>) -> Int32 {
    return Int32(truncatingIfNeeded: atol(s))
}
func isupper(_ c: Int32) -> Int32 { c >= 65 && c <= 90 ? 1 : 0 }
func islower(_ c: Int32) -> Int32 { c >= 97 && c <= 122 ? 1 : 0 }
func isalpha(_ c: Int32) -> Int32 { isupper(c) + islower(c) }
func isdigit(_ c: Int32) -> Int32 { c >= 48 && c <= 57 ? 1 : 0 }
func isalnum(_ c: Int32) -> Int32 { isalpha(c) + isdigit(c) }
func isspace(_ c: Int32) -> Int32 { c == 32 || (c >= 9 && c <= 13) ? 1 : 0 }
func ispunct(_ c: Int32) -> Int32 { c > 32 && c < 127 && isalnum(c) == 0 ? 1 : 0 }
func isxdigit(_ c: Int32) -> Int32 { isdigit(c) + (c >= 65 && c <= 70 || c >= 97 && c <= 102 ? 1 : 0) }
func toupper(_ c: Int32) -> Int32 { islower(c) != 0 ? c - 32 : c }
func tolower(_ c: Int32) -> Int32 { isupper(c) != 0 ? c + 32 : c }
func qsort(
    _ p: UnsafeMutableRawPointer!, _ count: Int, _ size: Int,
    _ compare: @escaping (UnsafeRawPointer?, UnsafeRawPointer?) -> Int32
) {
    if count < 2 {
        return
    }
    let all = UnsafeRawPointer(p!)
    let order = Array(0..<count).sorted { compare(all + $0 * size, all + $1 * size) < 0 }
    let copy = UnsafeMutableRawPointer.allocate(byteCount: count * size, alignment: 16)
    copy.copyMemory(from: all, byteCount: count * size)
    for i in 0..<count {
        (p! + i * size).copyMemory(from: UnsafeRawPointer(copy + order[i] * size), byteCount: size)
    }
    copy.deallocate()
}
