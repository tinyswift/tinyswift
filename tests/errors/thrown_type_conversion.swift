// expect-error: 6:3: invalid conversion of thrown error type 'B' to 'A'
enum A: Error { case a }
enum B: Error { case b }
func f(_ g: () throws(A) -> Void) {}
func h() throws(B) {}
f(h)
