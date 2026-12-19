struct P { var x: Int; var y: Int }
let p = P(x: 1, z: 2)
// expect-error: 2:20: incorrect argument label in call (have 'z:', expected 'y:')
