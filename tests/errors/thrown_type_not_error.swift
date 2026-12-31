// expect-error: 2:18: thrown type 'Int' does not conform to the 'Error' protocol
let g: () throws(Int) -> Void = {}
