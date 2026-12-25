let l = make_list()
print(count(UnsafePointer(l)))
let first = l.pointee.head
print(first.pointee.value, first.pointee.next.pointee.value, first.pointee.label[0])
print(Int(bitPattern: UnsafeRawPointer(first.pointee.next.pointee.next)) == 0)
first.pointee.next.pointee.value = 10
print(count(UnsafePointer(l)))
let argv = UnsafeMutablePointer<UnsafeMutablePointer<Int8>>.allocate(capacity: 2)
argv[0] = UnsafeMutablePointer(mutating: first.pointee.label)
argv[1] = UnsafeMutablePointer(mutating: first.pointee.label)
print(argc_len(2, argv))
let h = UnsafeMutablePointer<OpaquePointer>.allocate(capacity: 1)
print(open_handle(first.pointee.label, h), h.pointee == l.pointee.h)
