// expect-error: 3:5: switch must be exhaustive
func f(_ c: Int?) -> Int {
    switch c {
    case .some(0): return 1
    case .none: return 0
    }
}
