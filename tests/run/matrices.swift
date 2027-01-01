// Matrix, complex numbers, polynomials and generic numeric code.
struct Matrix<T: Numeric>: Equatable, CustomStringConvertible where T: Equatable { let rows: Int, cols: Int; private var cells: [T]
    init(_ rows: [[T]]) { self.rows = rows.count; cols = rows.first?.count ?? 0; cells = rows.flatMap { $0 } }
    init(rows: Int, cols: Int, _ f: (Int, Int) -> T) { self.rows = rows; self.cols = cols; cells = (0..<rows * cols).map { f($0 / cols, $0 % cols) } }
    static func identity(_ n: Int) -> Matrix { Matrix(rows: n, cols: n) { $0 == $1 ? 1 : 0 } }
    subscript(r: Int, c: Int) -> T { get { precondition((0..<rows).contains(r) && c < cols); return cells[r * cols + c] } set { cells[r * cols + c] = newValue } }
    subscript(row r: Int) -> ArraySlice<T> { cells[(r * cols)..<((r + 1) * cols)] }
    var transposed: Matrix { Matrix(rows: cols, cols: rows) { self[$1, $0] } }
    static func * (a: Matrix, b: Matrix) -> Matrix { precondition(a.cols == b.rows); return Matrix(rows: a.rows, cols: b.cols) { r, c in (0..<a.cols).reduce(0) { $0 + a[r, $1] * b[$1, c] } } }
    static func ^ (m: Matrix, n: Int) -> Matrix { n == 0 ? identity(m.rows) : n % 2 == 0 ? (m * m) ^ (n / 2) : m * (m ^ (n - 1)) }
    var description: String { (0..<rows).map { r in self[row: r].map { "\($0)" }.joined(separator: " ") }.joined(separator: "\n") } }
let fib = Matrix([[1, 1], [1, 0]]) ^ 30; print(fib[0, 1]); print(Matrix([[1, 2, 3], [4, 5, 6]]).transposed)
var m = Matrix<Double>.identity(2); m[0, 1] = 0.5; m[1, 0] += 2; print(m * m == m, m)
struct Complex: Numeric, CustomStringConvertible { var re: Double, im: Double; init(_ re: Double, _ im: Double = 0) { self.re = re; self.im = im }; init(integerLiteral n: Int) { self.init(Double(n)) }; init?<S: BinaryInteger>(exactly n: S) { guard let d = Double(exactly: n) else { return nil }; self.init(d) }
    var magnitude: Double { (re * re + im * im).squareRoot() }
    static func + (a: Self, b: Self) -> Self { .init(a.re + b.re, a.im + b.im) }; static func - (a: Self, b: Self) -> Self { .init(a.re - b.re, a.im - b.im) }
    static func * (a: Self, b: Self) -> Self { .init(a.re * b.re - a.im * b.im, a.re * b.im + a.im * b.re) }; static func *= (a: inout Self, b: Self) { a = a * b }
    static let i = Complex(0, 1); var description: String { im == 0 ? "\(re)" : "\(re)\(im < 0 ? "-" : "+")\(abs(im))i" } }
print(Matrix<Complex>([[.i, 1], [2, Complex(1, -1)]]) ^ 2, Complex.i * .i, [Complex(1), .i, 3].reduce(0, +), Complex(3, 4).magnitude)
func mandel(_ c: Complex, _ n: Int = 50) -> Int { var z: Complex = 0; for k in 0..<n { if z.magnitude > 2 { return k }; z *= z; z += c }; return n }
print(stride(from: -1.0, through: 1, by: 1).map { y in stride(from: -2.0, through: 0.5, by: 0.5).map { x in mandel(Complex(x, y)) > 20 ? "#" : "." }.joined() })
struct Polynomial<C: SignedNumeric & Comparable>: ExpressibleByArrayLiteral { var c: [C]; init(arrayLiteral e: C...) { c = e }; init(_ c: [C]) { self.c = c }
    func callAsFunction(_ x: C) -> C { c.reversed().reduce(0) { $0 * x + $1 } }
    static prefix func - (p: Self) -> Self { Self(p.c.map { -$0 }) }; var derivative: Self { var k: C = 0; return Self(c.dropFirst().map { k += 1; return $0 * k }) } }
let p: Polynomial = [1, -3, 2]; print(p(2), (-p)(2), p.derivative.c, p.derivative(3)); let q: Polynomial<Double> = [0.5, 0, 1]; print(q(1.5), q.derivative.derivative.c)
