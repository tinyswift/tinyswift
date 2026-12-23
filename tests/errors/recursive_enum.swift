enum Expr {
    case num(Int)
    case add(Expr, Expr)
}
// expect-error: 1:6: recursive enum 'Expr' is not marked 'indirect'
