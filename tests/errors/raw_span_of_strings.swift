// expect-error: 4:19: property 'bytes' requires that 'String' conform to 'BitwiseCopyable'
func f() {
    let xs = ["a"]
    print(xs.span.bytes.byteCount)
}
f()
