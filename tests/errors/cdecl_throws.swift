// expect-error: 2:21: '@_cdecl' functions cannot be generic, throw, be async or take 'inout' parameters
@_cdecl("c_f") func f(_ x: inout Int) { x = 1 }
