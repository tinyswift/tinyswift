// flags: -lc
// Text in other encodings than UTF-8.
import Foundation

func bytes(_ d: Data?) -> String {
    d.map { $0.map { String($0, radix: 16) }.joined(separator: " ") } ?? "nil"
}

let text = "Åse €"
let all: [(String, String.Encoding)] = [
    ("utf8", .utf8), ("utf16le", .utf16LittleEndian), ("utf16be", .utf16BigEndian), ("latin1", .isoLatin1),
    ("windows", .windowsCP1252), ("ascii", .ascii), ("utf32le", .utf32LittleEndian),
]
for (name, encoding) in all {
    let d = text.data(using: encoding)
    print(name, bytes(d), d.flatMap { String(data: $0, encoding: encoding) } ?? "-")
}
print(bytes("abc".data(using: .ascii)), bytes("é".data(using: .isoLatin1)))
print(String(bytes: [0x68, 0x69], encoding: .ascii)!, String(bytes: [0xff, 0x41] as [UInt8], encoding: .utf8) == nil)
print(String(data: Data([0xe9, 0x41]), encoding: .isoLatin1)!, String(data: Data([0xe9]), encoding: .ascii) == nil)
print("héllo".lengthOfBytes(using: .utf8), "héllo".lengthOfBytes(using: .utf16), "é".canBeConverted(to: .ascii))
let chosen: String.Encoding = .utf8
print(String(bytes: Array("ünï".utf8), encoding: chosen)!, chosen == String.Encoding.utf8)

let path = NSTemporaryDirectory() + "tinyswift-encodings-\(UUID().uuidString)"
try "naïve".write(toFile: path, atomically: true, encoding: .isoLatin1)
print(try Data(contentsOf: URL(fileURLWithPath: path)).count)
print(try String(contentsOfFile: path, encoding: .isoLatin1))
do {
    print(try String(contentsOfFile: path, encoding: .utf8))
} catch {
    print("not UTF-8")
}
try FileManager.default.removeItem(atPath: path)
