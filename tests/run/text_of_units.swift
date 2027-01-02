// Text from UTF-16 and UTF-32, and where elements are in a set.
import Swift

let units: [UInt16] = [72, 0xd83d, 0xde00, 0xd800, 33]
print(String(decoding: units, as: UTF16.self), String(decoding: "né".utf16, as: Unicode.UTF16.self))
print(String(decoding: [72, 0x1f600] as [UInt32], as: UTF32.self), String(decoding: [72] as [UInt8], as: Unicode.UTF8.self))
print(CommandLine.argc)
var s: Set = [1]
print(s[s.startIndex], s.firstIndex(of: 1) == s.startIndex, s.index(after: s.startIndex) == s.endIndex)
if let i = s.firstIndex(of: 1) {
    print(s.remove(at: i), s)
}
