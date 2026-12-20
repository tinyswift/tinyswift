import _Volatile

let r = VolatileMappedRegister<Double>(unsafeBitPattern: 0x1000)
// expect-error: 3:9: volatile registers hold fixed-width integers, not 'Double'
