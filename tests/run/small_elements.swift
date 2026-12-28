// Arrays of small numbers, whose elements take as many bytes as they need,
// and dictionaries whose values are changed in place.
func grow<T>(_ values: [T], _ times: Int) -> [T] {
    var out: [T] = []
    for _ in 0..<times {
        for v in values {
            out.append(v)
        }
    }
    return out
}

func report<T>(_ name: String, _ values: [T]) {
    let many = grow(values, 7)
    var copy = many
    copy.swapAt(0, copy.count - 1)
    copy[1] = copy[2]
    print(name, many.count, many[many.count - 2], copy[0], copy[1], copy[copy.count - 1])
    copy.insert(values[1], at: 3)
    let gone = copy.remove(at: 0)
    copy.append(contentsOf: copy)
    copy.removeLast()
    print(name, gone, copy.count, copy[2], many.reversed()[0])
    print(values)
}

report("Bool", [true, false, false, true, true])
report("Int8", [Int8(-128), 127, 0, -1, 5])
report("UInt8", [UInt8(255), 0, 128, 7, 9])
report("Int16", [Int16(-32768), 32767, 0, -1, 5])
report("UInt16", [UInt16(65535), 0, 32768, 7, 9])
report("Int32", [Int32(-2_147_483_648), 2_147_483_647, 0, -1, 5])
report("UInt32", [UInt32(4_294_967_295), 0, 2_147_483_648, 7, 9])
report("Float", [Float(1.5), -0.25, 0, 1e10, 3])
report("Int", [Int.min, Int.max, 0, -1, 5])
report("Double", [1.5, -0.25, 0, 1e100, 3])
report("String", ["a", "", "ccc", "d", "e"])

var flags = [Bool](repeating: false, count: 9)
for i in stride(from: 0, to: 9, by: 3) {
    flags[i] = true
}
let before = flags
flags[1] = true
print(before, flags)
var bytes = [UInt8](repeating: 200, count: 3)
bytes[1] += 55
bytes.append(1)
print(bytes, bytes == [200, 255, 200, 1], bytes.sorted())
print([UInt8](repeating: 1, count: 0).count)
let rows: [[Int8]] = [[Int8(1), 2], [3], []]
var changed = rows
changed[0][1] = -2
changed[2].append(4)
print(rows, changed)

var groups: [String: [UInt16]] = [:]
for n in 0..<20 {
    groups[n % 3 == 0 ? "fizz" : "other", default: []].append(UInt16(n))
}
let saved = groups
groups["fizz", default: []][0] = 999
groups["none", default: [7]].append(8)
print(groups["fizz"]!, saved["fizz"]!, groups["none"]!, saved["none"] == nil)
var tally: [Int: UInt8] = [:]
for n in 0..<100 {
    tally[n * n % 10, default: 0] += 1
}
let tallyBefore = tally
tally[4, default: 0] += 100
for k in tally.keys.sorted() {
    print(k, tally[k]!, tallyBefore[k]!)
}
