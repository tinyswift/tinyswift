// expect-error: 6:6: function declares an opaque return type, but the return statements in its body do not have matching underlying types
protocol P {}
extension Int: P {}
extension String: P {}

func pick<T: P>(_ t: T, _ first: Bool) -> some P {
    if first {
        return t
    }
    return "text"
}
_ = pick(1, true)
