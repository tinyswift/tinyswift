// Reads a log from standard input and adds up the bytes sent per path.
var totals: [String: Int] = [:]
var skipped = 0
while let line = readLine() {
    let fields = line.split(separator: " ")
    if fields.count == 4, let bytes = Int(fields[3]) {
        totals[String(fields[1]), default: 0] += bytes
    } else {
        skipped += 1
    }
}
let top = totals.sorted { $0.value != $1.value ? $0.value > $1.value : $0.key < $1.key }
for i in 0..<min(5, top.count) {
    print(top[i].key, top[i].value)
}
print(totals.count, skipped)
