// expect-error: 3:18: '@_extern(wasm)' function parameter of type 'String' cannot be a Wasm value
@_extern(wasm, module: "env", name: "log")
func log(_ text: String)
