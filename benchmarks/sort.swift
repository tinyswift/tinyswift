// Sorts 3 million records with the standard library, by a key and then
// by the order of a closure.
struct Record {
    let key: Int
    let value: Int
}

var seed = 42
func random() -> Int {
    seed = (seed &* 1_103_515_245 &+ 12345) & 0x7fff_ffff
    return seed
}

var records: [Record] = []
for i in 0..<3_000_000 {
    records.append(Record(key: random() / 1000, value: i))
}
records.sort { $0.key != $1.key ? $0.key < $1.key : $0.value < $1.value }
var hash = 0
for (i, r) in records.enumerated() {
    hash = (hash &* 31 &+ (r.value ^ i)) & 0xffff_ffff
}
print(records[0].key, records[records.count - 1].key, hash)
