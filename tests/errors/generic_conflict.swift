// expect-error: 5:15: conflicting arguments to generic parameter 'T' ('Int' vs. 'String')
func same<T>(_ a: T, _ b: T) -> Bool {
    return true
}
print(same(1, "one"))
