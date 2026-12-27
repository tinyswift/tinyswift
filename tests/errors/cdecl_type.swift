// expect-error: 2:21: '@_cdecl' function type 'String' cannot be represented in C
@_cdecl("c_f") func f(_ x: String) {}
