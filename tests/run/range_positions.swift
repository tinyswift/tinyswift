// A range of integers is a collection: its positions are its elements.

let r = 3..<9
print(r[4], r[4..<6])
var total = 0
for i in r.indices {
    total += r[i]
}
print(total)
print(r.index(after: 3), r.index(before: 5), r.index(3, offsetBy: 4), r.distance(from: 3, to: 7))
