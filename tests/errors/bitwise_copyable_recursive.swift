// expect-error: 2:8: value type 'Handle' cannot have a stored property that recursively contains it
struct Handle: BitwiseCopyable {
    var name: Handle
}
