struct Box<T> {
    let value: T
    // expect-error: 4:12: generic types nested in generic types are not supported yet
    struct Label<U> {
        let text: U
    }
}
