// A program with a protocol called Collection of its own.
protocol Collection { var size: Int { get } }
extension Array: Collection { var size: Int { return count } }
extension String: Collection { var size: Int { return 7 } }
func n<C: Collection>(_ c: C) -> Int { return c.size }
print(n([1, 2]), n("abc"))
