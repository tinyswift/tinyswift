func greet(for name: String, in place: String) -> String {
    return "\(name) in \(place)"
}

func pick(_ xs: [Int], default fallback: Int) -> Int {
    return xs.first ?? fallback
}

func times(repeat n: Int, while limit: Int) -> Int {
    return n < limit ? n : limit
}

print(greet(for: "Ann", in: "Paris"))
print(pick([], default: 7), pick([3], default: 7))
print(times(repeat: 5, while: 3))
