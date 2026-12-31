// Foundation's `Data`: bytes, slices, base64, as a collection and in JSON.
import Foundation

var d = Data([1, 2, 3, 250])
let first: UInt8 = d.first ?? 0
let last: UInt8 = d.last ?? 0
print(d, d.count, d[0], d[3], first, last)
d.append(7)
d.append(contentsOf: [8, 9])
d.append(Data([10]))
d[1] = 20
print(Array(d))
let part = d[2..<5]
print(part.startIndex, part.endIndex, part[2], Array(part), part == Data([3, 250, 7]))
print(Array(d.subdata(in: 0..<2)), d.subdata(in: 1..<3).startIndex)
print(Data(count: 3) == Data(repeating: 0, count: 3), Data([5]), Data())

let hello = Data("Hello, World!".utf8)
print(hello.base64EncodedString())
for text in ["", "f", "fo", "foo", "foob", "fooba", "foobar"] {
    let coded = Data(text.utf8).base64EncodedString()
    let back = Data(base64Encoded: coded)
    print(coded, back.map { String(decoding: $0, as: UTF8.self) } ?? "nil")
}
print(Data(base64Encoded: "Zg") == nil, Data(base64Encoded: "Z!==") == nil)
print(String(data: Data([0xff, 0xfe]), encoding: .utf8) ?? "not text")
print(String(data: hello, encoding: .utf8) ?? "not text")
print(String(decoding: hello.prefix(5), as: UTF8.self))

print(hello.map { Int($0) }.reduce(0, +), hello.contains(33), hello.firstIndex(of: 44) ?? -1)
print(Array(hello.dropFirst(7).reversed()).count, hello.suffix(3).startIndex)
print(hello.prefix(4).map { String($0, radix: 16) }.joined(separator: " "))
var sum = 0
for byte in d {
    sum += Int(byte)
}
print(sum, d.sorted())
let names: [Data: Int] = [Data([1]): 1, Data([2]): 2]
print(names[Data([2])] ?? 0, Set([Data([1]), Data([1])]).count)
d.removeFirst()
d.removeAll { $0 > 200 }
print(Array(d))
// (The first index is not 0 any more.)
let start = d.startIndex
d.replaceSubrange(start..<(start + 2), with: [1, 1, 1])
d.insert(99, at: start + 1)
print(Array(d), Array(d + Data([4])))

struct Message: Codable, Equatable {
    var body: Data
    var parts: [Data]
}
let m = Message(body: hello, parts: [Data([1, 2]), Data()])
let json = try JSONEncoder().encode(m)
let back = try JSONDecoder().decode(Message.self, from: json)
print(back == m, back.body.count, back.parts.count)
do {
    _ = try JSONDecoder().decode([Data].self, from: Data("[\"*\"]".utf8))
} catch DecodingError.dataCorrupted(let context) {
    print(context.debugDescription)
}
