// expect-error: 7:6: cannot convert value of type 'UnsafeMutablePointer<Named>' to specified type 'UnsafeMutablePointer<String>'
struct Named {
    var id: Int
    var name: String
}
func read(_ p: UnsafeMutablePointer<String>) {}
read(UnsafeMutablePointer<Named>.allocate(capacity: 1))
