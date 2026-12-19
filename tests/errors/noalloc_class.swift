// flags: --no-alloc
// expect-error: 6:9: creating a class instance allocates memory
class Box {
    var v = 0
}
let b = Box()
