// expect-error: 2:27: parameter of noncopyable type 'T' must specify ownership
func f<T: ~Copyable>(_ x: T) {}
