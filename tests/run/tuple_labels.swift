// A tuple with labels is one without them, and the other way round.
func pair(_ n: Int) -> (name: String, n: Int) { (name: "n\(n)", n: n) }
func plain(_ t: (String, Int)) -> String { "\(t.0) \(t.1)" }
let p = (x: 1, y: 2.5)
let q: (Int, Double) = p
print(q, p == q)
print(plain(pair(3)))
let one = ("a" + "\(q.0)", 4)
let two: (word: String, count: Int) = one
print(two.word, two.count, one)
var list: [(String, Int)] = []
list.append(pair(5))
list.append(two)
print(list.map { plain($0) })
let maybe: (String, Int)? = pair(9)
print(maybe!.0)
func swapped(_ t: (String, Int)) -> (count: Int, word: String) { (t.1, t.0) }
print(swapped(pair(7)).word, swapped(two))
