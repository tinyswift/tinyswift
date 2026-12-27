// expect-error: 3:21: two '@_cdecl' functions are named 'c_f'
@_cdecl("c_f") func f() {}
@_cdecl("c_f") func g() {}
