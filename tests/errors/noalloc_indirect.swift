// flags: --no-alloc
// expect-error: 7:9: an 'indirect' enum case allocates memory
indirect enum L {
    case e
    case n(Int, L)
}
let x = L.n(1, .e)
print(x)
