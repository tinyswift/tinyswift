// expect-error: 3:8: value type 'Leaf' cannot have a stored property that recursively contains it
// The layout of types that are part of themselves.
struct Leaf { var tree: Tree; var n: Int8 }
struct Tree { var left: Leaf?; var pair: (Int, Leaf) }
print(MemoryLayout<Leaf>.size, MemoryLayout<Tree>.stride)
