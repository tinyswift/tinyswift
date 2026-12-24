// expect-error: 5:6: duplicate Wasm export name 'f'
@_expose(wasm, "f")
func f() -> Int { 1 }
@_expose(wasm, "f")
func g() -> Int { 2 }
print(f() + g())
