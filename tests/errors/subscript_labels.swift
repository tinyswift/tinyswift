struct Matrix {
    var values = [0, 0, 0, 0]
    subscript(row: Int, column: Int) -> Int {
        return values[row * 2 + column]
    }
}
let m = Matrix()
// expect-error: 9:7: no subscript of 'Matrix' accepts the argument labels '(row:column:)'
print(m[row: 1, column: 0])
