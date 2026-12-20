func format(_ d: Double) -> String {
    let whole = Int(d)
    let tenths = Int((d - Double(whole)) * 10)
    return "\(whole).\(tenths)"
}
