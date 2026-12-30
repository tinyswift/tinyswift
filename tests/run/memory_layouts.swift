// How Swift lays out types in memory.
struct A { var a: Int8; var b: Int32; var c: Bool }
struct N { var a: A; var b: Int8 }
enum E { case a, b, c }
class C {}
struct Empty {}
print(MemoryLayout<Int>.size, MemoryLayout<Int16>.stride, MemoryLayout<Double>.alignment)
print(MemoryLayout<A>.size, MemoryLayout<A>.stride, MemoryLayout<A>.alignment)
print(MemoryLayout<N>.size, MemoryLayout<N>.stride, MemoryLayout<N>.alignment)
print(MemoryLayout<Empty>.size, MemoryLayout<Empty>.stride, MemoryLayout<Empty>.alignment)
print(MemoryLayout<Int?>.size, MemoryLayout<Int?>.stride, MemoryLayout<Bool?>.size, MemoryLayout<C?>.size, MemoryLayout<E?>.size)
print(MemoryLayout<String>.size, MemoryLayout<[Int]>.size, MemoryLayout<(Int8, Int)>.size, MemoryLayout<(Int, Int8)>.size)
print(MemoryLayout.size(ofValue: 3 as Int32), MemoryLayout<UnsafePointer<Int>?>.size, MemoryLayout<UInt8?>.stride)
func bits<T: FixedWidthInteger>(_ x: T) -> Int { MemoryLayout<T>.size * 8 }
print(bits(UInt16(3)), bits(3))
func both<T>(_ x: T) -> Int { MemoryLayout<T>.stride + MemoryLayout<T?>.stride }
print(both(3), both("a"))
