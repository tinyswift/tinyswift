// expect-error: 5:5: deinitializer cannot be declared in enum 'Door' that conforms to 'Copyable'
enum Door {
    case open

    deinit { print("gone") }
}
