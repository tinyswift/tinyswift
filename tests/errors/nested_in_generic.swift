struct Box<T> {
    let value: T
    // expect-error: 4:5: types nested in generic types are not supported yet
    struct Label {
        let text: String
    }
}
