// expect-error: 6:9: pointers to 'Named' are not supported yet (only to integers, floating point, Bool, pointers and structs of those)
struct Named {
    var id: Int
    var name: String
}
let p = UnsafeMutablePointer<Named>.allocate(capacity: 1)
print(p)
