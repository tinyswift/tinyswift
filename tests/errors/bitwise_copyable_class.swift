// expect-error: 2:8: type 'Handle' does not conform to protocol 'BitwiseCopyable'
struct Handle: BitwiseCopyable {
    var name: String
}
