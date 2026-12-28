// expect-error: 2:21: '@_cdecl' cannot export overloaded function 'f'
@_cdecl("c_f") func f(_ x: Int) -> Int { return x }
func f(_ x: Double) -> Double { return x }
