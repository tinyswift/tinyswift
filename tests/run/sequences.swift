struct Countdown: Sequence, IteratorProtocol {
    var count: Int

    mutating func next() -> Int? {
        if count == 0 {
            return nil
        }
        count -= 1
        return count + 1
    }
}

struct Fibs: Sequence {
    let limit: Int

    func makeIterator() -> FibIterator {
        return FibIterator(limit: limit)
    }
}

struct FibIterator: IteratorProtocol {
    let limit: Int
    var a = 0
    var b = 1

    mutating func next() -> Int? {
        if a > limit {
            return nil
        }
        let r = a
        (a, b) = (b, a + b)
        return r
    }
}

final class Words: Sequence {
    let text: [String]

    init(_ text: [String]) {
        self.text = text
    }

    func makeIterator() -> WordIterator {
        return WordIterator(words: text, index: 0)
    }
}

struct WordIterator: IteratorProtocol {
    let words: [String]
    var index: Int

    mutating func next() -> String? {
        guard index < words.count else { return nil }
        index += 1
        return words[index - 1]
    }
}

for n in Countdown(count: 3) {
    print(n)
}
var total = 0
for f in Fibs(limit: 50) {
    total += f
}
print(total)
for w in Words(["a", "bc"]) {
    print(w, w.count)
}
let cd = Countdown(count: 2)
for _ in cd {
    print("tick")
}
print(cd.count)
