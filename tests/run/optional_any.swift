// Optionals and arrays of `Any` as an `Any`, and objects known as `AnyObject`.
let a: Any? = 1
let b: Any = a as Any
print(b)
let c: Any = a
print(c)
func f(_ x: Any) { print(x) }
f(a)
let n: Any? = nil
f(n as Any)
final class K {}
let k = K(), o: AnyObject = k
print(ObjectIdentifier(o) == ObjectIdentifier(k), ObjectIdentifier(K()) == ObjectIdentifier(k))
let all: [Any] = [1, "s"]
f(all); f(all as Any); f(["k": all]); f([k as AnyObject].count)
if let back = (all as Any) as? [Any] { print(back.count) }
if let v = b as? Int { print(v + 1) }
print((a as Any) is Int, (n as Any) is Int)
