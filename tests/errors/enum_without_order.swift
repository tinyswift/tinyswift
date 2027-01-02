// expect-error: 7:6: type 'Shape' does not conform to protocol 'Comparable'
struct Size: Equatable {
    var width: Int
}

// (What a case holds has no order.)
enum Shape: Comparable {
    case dot
    case box(Size)
}

print(Shape.dot < .dot)
