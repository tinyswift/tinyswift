// Integer literals that only 128-bit integers and `Double` hold.

let most: Int128 = 170141183460469231731687303715884105727
let least: Int128 = -170141183460469231731687303715884105727
let mask: UInt128 = 0xffff_0000_1111_2222_3333
let float: Double = 100000000000000000000
print(most == Int128.max, least - 1 == Int128.min, mask, float)
print(0x7fff_ffff_ffff_ffff_ffff as Int128, String(mask, radix: 16))

func add(_ x: Int128) -> Int128 {
    x + 20000000000000000000
}

print(add(-18446744073709551616), [1, 99999999999999999999] as [Int128])
