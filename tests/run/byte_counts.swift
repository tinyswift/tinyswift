import Foundation
let f = ByteCountFormatter()
for n: Int64 in [0, 1, 500, 1000, 1024, 1536, 999_999, 1_500_000, 123_456_789, 5_368_709_120, -2048] { print(f.string(fromByteCount: n)) }
f.countStyle = .memory
for n: Int64 in [1024, 1_048_576, 1_610_612_736] { print(f.string(fromByteCount: n)) }
f.allowedUnits = [.useKB]; f.includesUnit = false; print(f.string(fromByteCount: 1_048_576))
print(ByteCountFormatter.string(fromByteCount: 2_000_000_000, countStyle: .file))
