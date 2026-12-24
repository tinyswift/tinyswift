// expect-error: 5:5: deinitializers are not yet supported on noncopyable enums
enum Door: ~Copyable {
    case open(Int)

    deinit { print("gone") }
}
