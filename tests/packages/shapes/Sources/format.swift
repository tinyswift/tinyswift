// Globals outside main.swift are initialized on first use.
let separator = makeSeparator()
var formatted = 0

func makeSeparator() -> String {
    print("(separator initialized)")
    return "."
}

func format(_ d: Double) -> String {
    formatted += 1
    let whole = Int(d)
    let tenths = Int((d - Double(whole)) * 10)
    return "\(whole)\(separator)\(tenths)"
}
