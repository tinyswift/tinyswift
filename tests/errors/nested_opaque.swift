// expect-error: 5:62: return type 'Int' does not conform to protocol 'Shape'
protocol Shape { func area() -> Int }
struct Square: Shape { func area() -> Int { 1 } }
func two() -> (some Shape, some Shape)? { (Square(), Square()) }
func wrong() -> (some Shape, some Shape) { let n = 1; return (Square(), n) }
