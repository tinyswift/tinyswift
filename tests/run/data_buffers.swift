// The bytes of a `Data` as a buffer.
import Foundation
var d = Data(capacity: 10)
d.append("abc".data(using: .utf8)!)
let n = d.withUnsafeBytes { (p: UnsafeRawBufferPointer) in p.count }
print(n)
let bytes: [UInt8] = [UInt8](d)
print(bytes)
print(d.map { String(format: "%02x", $0) }.joined())
print(d as Any)
print("\(d)")
func f(_ x: some Collection<UInt8>) -> Int { x.count }
print(f(d))
d.withUnsafeMutableBytes { (p: UnsafeMutableRawBufferPointer) in p[0] = 122 }
print(String(decoding: d, as: UTF8.self))
