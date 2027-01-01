// Static properties of other types as patterns.
enum C { static let limit = 3 }
switch 3 { case C.limit: print("limit"); default: print("no") }
struct Keys { static let up = "u"; static var down: String { "d" }; enum Code { static let esc: UInt8 = 27 } }
for k in ["u", "d", "x"] { switch k { case Keys.up: print("up"); case Keys.down: print("down"); default: print("?") } }
let b: UInt8 = 27; if case Keys.Code.esc = b { print("esc") }
switch Int.max { case Int.max: print("max"); case Int.min: print("min"); default: break }
let o: Int? = 3; switch o { case C.limit: print("some limit"); case nil: print("nil"); default: print("other") }
switch (3, "u") { case (C.limit, Keys.up): print("both"); case (C.limit, _): print("one"); default: break }
