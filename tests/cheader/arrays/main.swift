// C arrays in structs are tuples, laid out as C lays them out.
let s = UnsafeMutablePointer<sample>.allocate(capacity: 1)
sample_fill(s, 7)
print(s.pointee.id, s.pointee.tag, s.pointee.weights.3, s.pointee.last)
s.pointee.weights.0 = 100
s.pointee.tag.2 = 10
print(sample_total(UnsafePointer(s)))
s.deallocate()
