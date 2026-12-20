// expect-error: 2:31: an '@_extern(c)' function cannot have a body
@_extern(c) func f() -> Int32 { 0 }
