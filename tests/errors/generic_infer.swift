// expect-error: 5:7: generic parameter 'T' could not be inferred
func make<T>() -> [T] {
    return []
}
print(make().count)
