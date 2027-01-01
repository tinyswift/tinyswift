// `CVarArg`, and what else formats take.
import Foundation
func log(_ format: String, _ values: CVarArg...) -> String { String(format: format, arguments: values) }
struct Row {
    let name: String
    let cells: [CVarArg]
    var text: String { name + String(format: " %d/%d %.1f%%", arguments: cells) }
}
print(log("%05d|%x|%.3f", 42, 255, 1.5), log("none"))
print(Row(name: "r", cells: [3, 4, 75.0]).text)
let mixed: [any CVarArg] = [Int8(-1), UInt16(7), Int64(9), Float(0.5)]
print(String(format: "%d %u %lld %g", arguments: mixed))
let one: CVarArg = 12
print(String(format: "%4d|", one), String(format: "%d %d", Int16(3), UInt8(4)))
print(String(format: "%.2f", locale: Locale(identifier: "en_US_POSIX"), 3.14159))
print(String(format: "%@ and %@", "a" as NSString, NSString(string: "b")))
print(String(format: "%@", NSNumber(value: 3)))
