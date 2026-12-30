// Range patterns for characters, text and numbers of every kind.
let c: Character = "g"
switch c { case "a"..."f": print(1); case "g"..<"z": print(2); default: print(3) }
let d = 2.5
switch d { case 0..<1: print(1); case 1...3: print(2); default: print(3) }
switch "b" { case "a"..."f": print(1); default: print(3) }
let u: UInt8 = 200
switch u { case 0...100: print(1); case 101...255: print(2); default: break }
if case 1...3 = d { print("in") }
