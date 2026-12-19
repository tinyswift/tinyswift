// expect-error: 3:5: type aliases inside generic types are not supported yet
struct G<T> {
    typealias Item = T
}
