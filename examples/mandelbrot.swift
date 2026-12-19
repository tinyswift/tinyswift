// ASCII Mandelbrot set.
func escapeTime(x: Double, y: Double, limit: Int) -> Int {
    var zr = 0.0
    var zi = 0.0
    var i = 0
    while i < limit && zr * zr + zi * zi <= 4 {
        let t = zr * zr - zi * zi + x
        zi = 2 * zr * zi + y
        zr = t
        i += 1
    }
    return i
}

for row in 0..<24 {
    for col in 0..<72 {
        let x = -2.2 + Double(col) * 3.0 / 72
        let y = -1.2 + Double(row) * 2.4 / 24
        let n = escapeTime(x: x, y: y, limit: 200)
        if n == 200 {
            print("#", terminator: "")
        } else if n > 8 {
            print("+", terminator: "")
        } else if n > 3 {
            print(".", terminator: "")
        } else {
            print(" ", terminator: "")
        }
    }
    print("")
}
