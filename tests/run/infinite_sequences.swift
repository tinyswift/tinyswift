let r = 2...; print((1...).prefix(3).map { $0 }, zip(1..., ["a", "b"]).map { "\($0)\($1)" }, (1...).first { $0 % 7 == 0 }!, r.contains(5))
struct E: Error {}
do { _ = try sequence(first: 1, next: { $0 + 1 }).first { if $0 == 5 { throw E() }; return false } } catch { print("thrown") }
print(sequence(first: 1, next: { $0 * 2 }).prefix { $0 < 9 }, stride(from: 0, to: 10, by: 3).lazy.map { $0 }.count, sequence(first: 3) { $0 > 0 ? $0 - 1 : nil }.contains(0))
