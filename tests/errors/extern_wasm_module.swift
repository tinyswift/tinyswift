// expect-error: 2:16: expected 'module:' in '@_extern(wasm)'
@_extern(wasm, name: "log")
func log(_ x: Int32)
