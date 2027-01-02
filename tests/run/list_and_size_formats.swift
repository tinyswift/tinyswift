// Lists and sizes of files as texts.
import Foundation

let us = Locale(identifier: "en_US")
let names = ["Ann", "Bob", "Cy"]
print(names.formatted(), names.formatted(.list(type: .or).locale(us)))
print(Array(names.prefix(2)).formatted(.list(type: .or)), [String]().formatted(.list(type: .and)).isEmpty)
print(names.formatted(.list(type: .and, width: .short).locale(us)))
print(names.formatted(.list(type: .and, width: .narrow).locale(us)))
print([1, 2, 1000].formatted(.list(memberStyle: .number, type: .and)))
print([0.5, 0.25].formatted(.list(memberStyle: .percent, type: .or)))

for size: Int64 in [1, 999, 1500, 1_500_000, 2_345_678_901] {
    print(size.formatted(.byteCount(style: .file)), size.formatted(.byteCount(style: .memory)))
}
print(Int64(0).formatted(.byteCount(style: .file)))
print(Int64(123_456).formatted(.byteCount(style: .file, allowedUnits: .bytes)))
