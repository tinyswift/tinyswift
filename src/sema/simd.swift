// Vectors of 2 to 64 numbers: `SIMD4<Float>` and the like.
protocol SIMDScalar: Hashable, Numeric {}
extension Int: SIMDScalar {
    typealias IntegerLiteralType = Int
}
extension Int8: SIMDScalar {
    typealias IntegerLiteralType = Int8
}
extension Int16: SIMDScalar {
    typealias IntegerLiteralType = Int16
}
extension Int32: SIMDScalar {
    typealias IntegerLiteralType = Int32
}
extension Int64: SIMDScalar {
    typealias IntegerLiteralType = Int64
}
extension UInt: SIMDScalar {
    typealias IntegerLiteralType = UInt
}
extension UInt8: SIMDScalar {
    typealias IntegerLiteralType = UInt8
}
extension UInt16: SIMDScalar {
    typealias IntegerLiteralType = UInt16
}
extension UInt32: SIMDScalar {
    typealias IntegerLiteralType = UInt32
}
extension UInt64: SIMDScalar {
    typealias IntegerLiteralType = UInt64
}
extension Float: SIMDScalar {
    typealias IntegerLiteralType = Float
}
extension Double: SIMDScalar {
    typealias IntegerLiteralType = Double
}

protocol SIMDStorage {
    associatedtype Scalar: SIMDScalar
    static var scalarCount: Int { get }
    init()
    subscript(_ index: Int) -> Scalar { get set }
}
extension SIMDStorage {
    var scalarCount: Int { return Self.scalarCount }
}

protocol SIMD: SIMDStorage, Hashable, CustomStringConvertible, ExpressibleByArrayLiteral {}

// Which of a vector's places hold `true`, a bit for each.
struct SIMDMask<Storage: SIMD>: Hashable, CustomStringConvertible {
    var __bits: UInt64 = 0
    init() {}
    init(__bits: UInt64) { self.__bits = __bits }
    init(repeating value: Bool) { __bits = value ? SIMDMask<Storage>.__all : 0 }
    init(arrayLiteral all: Bool...) {
        for i in 0..<all.count {
            self[i] = all[i]
        }
    }
    static func random() -> SIMDMask<Storage> {
        return SIMDMask<Storage>(__bits: __tsRandomNext() & __all)
    }
    static var scalarCount: Int { return Storage.scalarCount }
    static var __all: UInt64 { return Storage.scalarCount == 64 ? UInt64.max : (1 << UInt64(Storage.scalarCount)) - 1 }
    var scalarCount: Int { return Storage.scalarCount }
    var indices: Range<Int> { return 0..<Storage.scalarCount }
    subscript(_ index: Int) -> Bool {
        get {
            precondition(index >= 0 && index < Storage.scalarCount)
            return __bits >> UInt64(index) & 1 == 1
        }
        set {
            precondition(index >= 0 && index < Storage.scalarCount)
            let bit: UInt64 = 1 << UInt64(index)
            __bits = newValue ? __bits | bit : __bits & ~bit
        }
    }
    static prefix func .! (a: SIMDMask<Storage>) -> SIMDMask<Storage> {
        return SIMDMask<Storage>(__bits: ~a.__bits & __all)
    }
    static func .& (a: SIMDMask<Storage>, b: SIMDMask<Storage>) -> SIMDMask<Storage> {
        return SIMDMask<Storage>(__bits: a.__bits & b.__bits)
    }
    static func .| (a: SIMDMask<Storage>, b: SIMDMask<Storage>) -> SIMDMask<Storage> {
        return SIMDMask<Storage>(__bits: a.__bits | b.__bits)
    }
    static func .^ (a: SIMDMask<Storage>, b: SIMDMask<Storage>) -> SIMDMask<Storage> {
        return SIMDMask<Storage>(__bits: a.__bits ^ b.__bits)
    }
    static func .&= (a: inout SIMDMask<Storage>, b: SIMDMask<Storage>) { a.__bits = a.__bits & b.__bits }
    static func .|= (a: inout SIMDMask<Storage>, b: SIMDMask<Storage>) { a.__bits = a.__bits | b.__bits }
    static func .^= (a: inout SIMDMask<Storage>, b: SIMDMask<Storage>) { a.__bits = a.__bits ^ b.__bits }
    var description: String {
        return "SIMDMask<\(Storage.self)>(" + indices.map { "\(self[$0])" }.joined(separator: ", ") + ")"
    }
}
func any<Storage: SIMD>(_ mask: SIMDMask<Storage>) -> Bool { return mask.__bits != 0 }
func all<Storage: SIMD>(_ mask: SIMDMask<Storage>) -> Bool { return mask.__bits == SIMDMask<Storage>.__all }

extension SIMD {
    var indices: Range<Int> { return 0..<Self.scalarCount }
    init(repeating value: Scalar) {
        self.init()
        for i in 0..<Self.scalarCount {
            self[i] = value
        }
    }
    init(arrayLiteral all: Scalar...) {
        precondition(all.count == Self.scalarCount, "Wrong number of elements in array literal")
        self.init()
        for i in 0..<Self.scalarCount {
            self[i] = all[i]
        }
    }
    init<S: Sequence>(_ all: S) where S.Element == Scalar {
        self.init()
        var i = 0
        for x in all {
            precondition(i < Self.scalarCount, "Too many elements in sequence.")
            self[i] = x
            i += 1
        }
        precondition(i == Self.scalarCount, "Not enough elements in sequence.")
    }
    static func == (a: Self, b: Self) -> Bool {
        for i in 0..<Self.scalarCount where a[i] != b[i] {
            return false
        }
        return true
    }
    func hash(into hasher: inout Hasher) {
        for i in 0..<Self.scalarCount {
            hasher.combine(self[i])
        }
    }
    var description: String {
        return "\(Self.self)(" + indices.map { "\(self[$0])" }.joined(separator: ", ") + ")"
    }
    static var zero: Self { return Self() }
    static func .== (a: Self, b: Self) -> SIMDMask<Self> { return __mask { a[$0] == b[$0] } }
    static func .!= (a: Self, b: Self) -> SIMDMask<Self> { return __mask { a[$0] != b[$0] } }
    static func .== (a: Self, b: Scalar) -> SIMDMask<Self> { return __mask { a[$0] == b } }
    static func .!= (a: Self, b: Scalar) -> SIMDMask<Self> { return __mask { a[$0] != b } }
    static func __mask(_ holds: (Int) -> Bool) -> SIMDMask<Self> {
        var out = SIMDMask<Self>()
        for i in 0..<Self.scalarCount where holds(i) {
            out[i] = true
        }
        return out
    }
    static func __made(_ value: (Int) -> Scalar) -> Self {
        var out = Self()
        for i in 0..<Self.scalarCount {
            out[i] = value(i)
        }
        return out
    }
    mutating func replace(with other: Self, where mask: SIMDMask<Self>) {
        for i in 0..<Self.scalarCount where mask[i] {
            self[i] = other[i]
        }
    }
    mutating func replace(with value: Scalar, where mask: SIMDMask<Self>) {
        for i in 0..<Self.scalarCount where mask[i] {
            self[i] = value
        }
    }
    func replacing(with other: Self, where mask: SIMDMask<Self>) -> Self {
        return Self.__made { mask[$0] ? other[$0] : self[$0] }
    }
    func replacing(with value: Scalar, where mask: SIMDMask<Self>) -> Self {
        return Self.__made { mask[$0] ? value : self[$0] }
    }
}
extension SIMD where Scalar: Comparable {
    static func .< (a: Self, b: Self) -> SIMDMask<Self> { return __mask { a[$0] < b[$0] } }
    static func .<= (a: Self, b: Self) -> SIMDMask<Self> { return __mask { a[$0] <= b[$0] } }
    static func .> (a: Self, b: Self) -> SIMDMask<Self> { return __mask { a[$0] > b[$0] } }
    static func .>= (a: Self, b: Self) -> SIMDMask<Self> { return __mask { a[$0] >= b[$0] } }
    static func .< (a: Self, b: Scalar) -> SIMDMask<Self> { return __mask { a[$0] < b } }
    static func .<= (a: Self, b: Scalar) -> SIMDMask<Self> { return __mask { a[$0] <= b } }
    static func .> (a: Self, b: Scalar) -> SIMDMask<Self> { return __mask { a[$0] > b } }
    static func .>= (a: Self, b: Scalar) -> SIMDMask<Self> { return __mask { a[$0] >= b } }
    func min() -> Scalar {
        var out = self[0]
        for i in 1..<Self.scalarCount where self[i] < out {
            out = self[i]
        }
        return out
    }
    func max() -> Scalar {
        var out = self[0]
        for i in 1..<Self.scalarCount where self[i] > out {
            out = self[i]
        }
        return out
    }
    mutating func clamp(lowerBound: Self, upperBound: Self) {
        self = clamped(lowerBound: lowerBound, upperBound: upperBound)
    }
    func clamped(lowerBound: Self, upperBound: Self) -> Self {
        return pointwiseMin(pointwiseMax(self, lowerBound), upperBound)
    }
}
func pointwiseMin<T: SIMD>(_ a: T, _ b: T) -> T where T.Scalar: Comparable {
    return T.__made { b[$0] < a[$0] ? b[$0] : a[$0] }
}
func pointwiseMax<T: SIMD>(_ a: T, _ b: T) -> T where T.Scalar: Comparable {
    return T.__made { b[$0] >= a[$0] ? b[$0] : a[$0] }
}
extension SIMD where Scalar: FixedWidthInteger {
    static var one: Self { return Self(repeating: 1) }
    func wrappedSum() -> Scalar {
        var out = self[0]
        for i in 1..<Self.scalarCount {
            out = out &+ self[i]
        }
        return out
    }
    static func random(in range: Range<Scalar>) -> Self { return __made { (_: Int) in Scalar.random(in: range) } }
    static func random(in range: ClosedRange<Scalar>) -> Self { return __made { (_: Int) in Scalar.random(in: range) } }
    static prefix func ~ (a: Self) -> Self { return __made { ~a[$0] } }
    static func &+ (a: Self, b: Self) -> Self { return __made { a[$0] &+ b[$0] } }
    static func &+ (a: Self, b: Scalar) -> Self { return __made { a[$0] &+ b } }
    static func &+ (a: Scalar, b: Self) -> Self { return __made { a &+ b[$0] } }
    static func &+= (a: inout Self, b: Self) { a = a &+ b }
    static func &+= (a: inout Self, b: Scalar) { a = a &+ b }
    static func &- (a: Self, b: Self) -> Self { return __made { a[$0] &- b[$0] } }
    static func &- (a: Self, b: Scalar) -> Self { return __made { a[$0] &- b } }
    static func &- (a: Scalar, b: Self) -> Self { return __made { a &- b[$0] } }
    static func &-= (a: inout Self, b: Self) { a = a &- b }
    static func &-= (a: inout Self, b: Scalar) { a = a &- b }
    static func &* (a: Self, b: Self) -> Self { return __made { a[$0] &* b[$0] } }
    static func &* (a: Self, b: Scalar) -> Self { return __made { a[$0] &* b } }
    static func &* (a: Scalar, b: Self) -> Self { return __made { a &* b[$0] } }
    static func &*= (a: inout Self, b: Self) { a = a &* b }
    static func &*= (a: inout Self, b: Scalar) { a = a &* b }
    static func / (a: Self, b: Self) -> Self { return __made { a[$0] / b[$0] } }
    static func / (a: Self, b: Scalar) -> Self { return __made { a[$0] / b } }
    static func / (a: Scalar, b: Self) -> Self { return __made { a / b[$0] } }
    static func /= (a: inout Self, b: Self) { a = a / b }
    static func /= (a: inout Self, b: Scalar) { a = a / b }
    static func % (a: Self, b: Self) -> Self { return __made { a[$0] % b[$0] } }
    static func % (a: Self, b: Scalar) -> Self { return __made { a[$0] % b } }
    static func % (a: Scalar, b: Self) -> Self { return __made { a % b[$0] } }
    static func %= (a: inout Self, b: Self) { a = a % b }
    static func %= (a: inout Self, b: Scalar) { a = a % b }
    static func & (a: Self, b: Self) -> Self { return __made { a[$0] & b[$0] } }
    static func & (a: Self, b: Scalar) -> Self { return __made { a[$0] & b } }
    static func & (a: Scalar, b: Self) -> Self { return __made { a & b[$0] } }
    static func &= (a: inout Self, b: Self) { a = a & b }
    static func &= (a: inout Self, b: Scalar) { a = a & b }
    static func | (a: Self, b: Self) -> Self { return __made { a[$0] | b[$0] } }
    static func | (a: Self, b: Scalar) -> Self { return __made { a[$0] | b } }
    static func | (a: Scalar, b: Self) -> Self { return __made { a | b[$0] } }
    static func |= (a: inout Self, b: Self) { a = a | b }
    static func |= (a: inout Self, b: Scalar) { a = a | b }
    static func ^ (a: Self, b: Self) -> Self { return __made { a[$0] ^ b[$0] } }
    static func ^ (a: Self, b: Scalar) -> Self { return __made { a[$0] ^ b } }
    static func ^ (a: Scalar, b: Self) -> Self { return __made { a ^ b[$0] } }
    static func ^= (a: inout Self, b: Self) { a = a ^ b }
    static func ^= (a: inout Self, b: Scalar) { a = a ^ b }
    static func &<< (a: Self, b: Self) -> Self { return __made { a[$0] &<< b[$0] } }
    static func &<< (a: Self, b: Scalar) -> Self { return __made { a[$0] &<< b } }
    static func &<< (a: Scalar, b: Self) -> Self { return __made { a &<< b[$0] } }
    static func &>> (a: Self, b: Self) -> Self { return __made { a[$0] &>> b[$0] } }
    static func &>> (a: Self, b: Scalar) -> Self { return __made { a[$0] &>> b } }
    static func &>> (a: Scalar, b: Self) -> Self { return __made { a &>> b[$0] } }
}
extension SIMD where Scalar: FloatingPoint {
    static var one: Self { return Self(repeating: 1) }
    func sum() -> Scalar {
        // (By halves, as Swift does.)
        var all = [Scalar]()
        for i in 0..<Self.scalarCount {
            all.append(self[i])
        }
        while all.count > 1 {
            var next = [Scalar]()
            let half = (all.count + 1) / 2
            for i in 0..<half {
                next.append(i + half < all.count ? all[i] + all[i + half] : all[i])
            }
            all = next
        }
        return all[0]
    }
    static prefix func - (a: Self) -> Self { return __made { -a[$0] } }
    func squareRoot() -> Self { return Self.__made { self[$0].squareRoot() } }
    mutating func formSquareRoot() { self = squareRoot() }
    func rounded(_ rule: FloatingPointRoundingRule = .toNearestOrAwayFromZero) -> Self {
        return Self.__made { self[$0].rounded(rule) }
    }
    mutating func round(_ rule: FloatingPointRoundingRule = .toNearestOrAwayFromZero) { self = rounded(rule) }
    func addingProduct(_ a: Self, _ b: Self) -> Self { return Self.__made { self[$0] + a[$0] * b[$0] } }
    func addingProduct(_ a: Scalar, _ b: Self) -> Self { return Self.__made { self[$0] + a * b[$0] } }
    func addingProduct(_ a: Self, _ b: Scalar) -> Self { return Self.__made { self[$0] + a[$0] * b } }
    mutating func addProduct(_ a: Self, _ b: Self) { self = addingProduct(a, b) }
    static func + (a: Self, b: Self) -> Self { return __made { a[$0] + b[$0] } }
    static func + (a: Self, b: Scalar) -> Self { return __made { a[$0] + b } }
    static func + (a: Scalar, b: Self) -> Self { return __made { a + b[$0] } }
    static func += (a: inout Self, b: Self) { a = a + b }
    static func += (a: inout Self, b: Scalar) { a = a + b }
    static func - (a: Self, b: Self) -> Self { return __made { a[$0] - b[$0] } }
    static func - (a: Self, b: Scalar) -> Self { return __made { a[$0] - b } }
    static func - (a: Scalar, b: Self) -> Self { return __made { a - b[$0] } }
    static func -= (a: inout Self, b: Self) { a = a - b }
    static func -= (a: inout Self, b: Scalar) { a = a - b }
    static func * (a: Self, b: Self) -> Self { return __made { a[$0] * b[$0] } }
    static func * (a: Self, b: Scalar) -> Self { return __made { a[$0] * b } }
    static func * (a: Scalar, b: Self) -> Self { return __made { a * b[$0] } }
    static func *= (a: inout Self, b: Self) { a = a * b }
    static func *= (a: inout Self, b: Scalar) { a = a * b }
    static func / (a: Self, b: Self) -> Self { return __made { a[$0] / b[$0] } }
    static func / (a: Self, b: Scalar) -> Self { return __made { a[$0] / b } }
    static func / (a: Scalar, b: Self) -> Self { return __made { a / b[$0] } }
    static func /= (a: inout Self, b: Self) { a = a / b }
    static func /= (a: inout Self, b: Scalar) { a = a / b }
}

struct SIMD2<Scalar: SIMDScalar>: SIMD {
    var x: Scalar
    var y: Scalar
    static var scalarCount: Int { return 2 }
    init() {
        x = Scalar.zero
        y = Scalar.zero
    }
    init(_ x: Scalar, _ y: Scalar) {
        self.x = x
        self.y = y
    }
    init(x: Scalar, y: Scalar) {
        self.x = x
        self.y = y
    }
    subscript(_ index: Int) -> Scalar {
        get {
            switch index {
            case 0: return x
            case 1: return y
            default: fatalError("vector index out of range")
            }
        }
        set {
            switch index {
            case 0: x = newValue
            case 1: y = newValue
            default: fatalError("vector index out of range")
            }
        }
    }
}
struct SIMD3<Scalar: SIMDScalar>: SIMD {
    var x: Scalar
    var y: Scalar
    var z: Scalar
    static var scalarCount: Int { return 3 }
    init() {
        x = Scalar.zero
        y = Scalar.zero
        z = Scalar.zero
    }
    init(_ x: Scalar, _ y: Scalar, _ z: Scalar) {
        self.x = x
        self.y = y
        self.z = z
    }
    init(x: Scalar, y: Scalar, z: Scalar) {
        self.x = x
        self.y = y
        self.z = z
    }
    init(_ xy: SIMD2<Scalar>, _ z: Scalar) {
        x = xy.x
        y = xy.y
        self.z = z
    }
    subscript(_ index: Int) -> Scalar {
        get {
            switch index {
            case 0: return x
            case 1: return y
            case 2: return z
            default: fatalError("vector index out of range")
            }
        }
        set {
            switch index {
            case 0: x = newValue
            case 1: y = newValue
            case 2: z = newValue
            default: fatalError("vector index out of range")
            }
        }
    }
}
struct SIMD4<Scalar: SIMDScalar>: SIMD {
    var x: Scalar
    var y: Scalar
    var z: Scalar
    var w: Scalar
    static var scalarCount: Int { return 4 }
    init() {
        x = Scalar.zero
        y = Scalar.zero
        z = Scalar.zero
        w = Scalar.zero
    }
    init(_ x: Scalar, _ y: Scalar, _ z: Scalar, _ w: Scalar) {
        self.x = x
        self.y = y
        self.z = z
        self.w = w
    }
    init(x: Scalar, y: Scalar, z: Scalar, w: Scalar) {
        self.x = x
        self.y = y
        self.z = z
        self.w = w
    }
    init(lowHalf: SIMD2<Scalar>, highHalf: SIMD2<Scalar>) {
        x = lowHalf.x
        y = lowHalf.y
        z = highHalf.x
        w = highHalf.y
    }
    init(_ xyz: SIMD3<Scalar>, _ w: Scalar) {
        x = xyz.x
        y = xyz.y
        z = xyz.z
        self.w = w
    }
    var lowHalf: SIMD2<Scalar> {
        get { return SIMD2<Scalar>(x, y) }
        set {
            x = newValue.x
            y = newValue.y
        }
    }
    var highHalf: SIMD2<Scalar> {
        get { return SIMD2<Scalar>(z, w) }
        set {
            z = newValue.x
            w = newValue.y
        }
    }
    var evenHalf: SIMD2<Scalar> {
        get { return SIMD2<Scalar>(x, z) }
        set {
            x = newValue.x
            z = newValue.y
        }
    }
    var oddHalf: SIMD2<Scalar> {
        get { return SIMD2<Scalar>(y, w) }
        set {
            y = newValue.x
            w = newValue.y
        }
    }
    subscript(_ index: Int) -> Scalar {
        get {
            switch index {
            case 0: return x
            case 1: return y
            case 2: return z
            case 3: return w
            default: fatalError("vector index out of range")
            }
        }
        set {
            switch index {
            case 0: x = newValue
            case 1: y = newValue
            case 2: z = newValue
            case 3: w = newValue
            default: fatalError("vector index out of range")
            }
        }
    }
}
struct SIMD8<Scalar: SIMDScalar>: SIMD {
    var lowHalf: SIMD4<Scalar>
    var highHalf: SIMD4<Scalar>
    static var scalarCount: Int { return 8 }
    init() {
        lowHalf = SIMD4<Scalar>()
        highHalf = SIMD4<Scalar>()
    }
    init(lowHalf: SIMD4<Scalar>, highHalf: SIMD4<Scalar>) {
        self.lowHalf = lowHalf
        self.highHalf = highHalf
    }
    init(_ v0: Scalar, _ v1: Scalar, _ v2: Scalar, _ v3: Scalar, _ v4: Scalar, _ v5: Scalar, _ v6: Scalar, _ v7: Scalar) {
        lowHalf = SIMD4<Scalar>(v0, v1, v2, v3)
        highHalf = SIMD4<Scalar>(v4, v5, v6, v7)
    }
    var evenHalf: SIMD4<Scalar> {
        get { return SIMD4<Scalar>.__made { self[$0 * 2] } }
        set {
            for i in 0..<4 {
                self[i * 2] = newValue[i]
            }
        }
    }
    var oddHalf: SIMD4<Scalar> {
        get { return SIMD4<Scalar>.__made { self[$0 * 2 + 1] } }
        set {
            for i in 0..<4 {
                self[i * 2 + 1] = newValue[i]
            }
        }
    }
    subscript(_ index: Int) -> Scalar {
        get { return index < 4 ? lowHalf[index] : highHalf[index - 4] }
        set {
            if index < 4 {
                lowHalf[index] = newValue
            } else {
                highHalf[index - 4] = newValue
            }
        }
    }
}
struct SIMD16<Scalar: SIMDScalar>: SIMD {
    var lowHalf: SIMD8<Scalar>
    var highHalf: SIMD8<Scalar>
    static var scalarCount: Int { return 16 }
    init() {
        lowHalf = SIMD8<Scalar>()
        highHalf = SIMD8<Scalar>()
    }
    init(lowHalf: SIMD8<Scalar>, highHalf: SIMD8<Scalar>) {
        self.lowHalf = lowHalf
        self.highHalf = highHalf
    }
    init(_ v0: Scalar, _ v1: Scalar, _ v2: Scalar, _ v3: Scalar, _ v4: Scalar, _ v5: Scalar, _ v6: Scalar, _ v7: Scalar, _ v8: Scalar, _ v9: Scalar, _ v10: Scalar, _ v11: Scalar, _ v12: Scalar, _ v13: Scalar, _ v14: Scalar, _ v15: Scalar) {
        lowHalf = SIMD8<Scalar>(v0, v1, v2, v3, v4, v5, v6, v7)
        highHalf = SIMD8<Scalar>(v8, v9, v10, v11, v12, v13, v14, v15)
    }
    var evenHalf: SIMD8<Scalar> {
        get { return SIMD8<Scalar>.__made { self[$0 * 2] } }
        set {
            for i in 0..<8 {
                self[i * 2] = newValue[i]
            }
        }
    }
    var oddHalf: SIMD8<Scalar> {
        get { return SIMD8<Scalar>.__made { self[$0 * 2 + 1] } }
        set {
            for i in 0..<8 {
                self[i * 2 + 1] = newValue[i]
            }
        }
    }
    subscript(_ index: Int) -> Scalar {
        get { return index < 8 ? lowHalf[index] : highHalf[index - 8] }
        set {
            if index < 8 {
                lowHalf[index] = newValue
            } else {
                highHalf[index - 8] = newValue
            }
        }
    }
}
struct SIMD32<Scalar: SIMDScalar>: SIMD {
    var lowHalf: SIMD16<Scalar>
    var highHalf: SIMD16<Scalar>
    static var scalarCount: Int { return 32 }
    init() {
        lowHalf = SIMD16<Scalar>()
        highHalf = SIMD16<Scalar>()
    }
    init(lowHalf: SIMD16<Scalar>, highHalf: SIMD16<Scalar>) {
        self.lowHalf = lowHalf
        self.highHalf = highHalf
    }
    init(_ v0: Scalar, _ v1: Scalar, _ v2: Scalar, _ v3: Scalar, _ v4: Scalar, _ v5: Scalar, _ v6: Scalar, _ v7: Scalar, _ v8: Scalar, _ v9: Scalar, _ v10: Scalar, _ v11: Scalar, _ v12: Scalar, _ v13: Scalar, _ v14: Scalar, _ v15: Scalar, _ v16: Scalar, _ v17: Scalar, _ v18: Scalar, _ v19: Scalar, _ v20: Scalar, _ v21: Scalar, _ v22: Scalar, _ v23: Scalar, _ v24: Scalar, _ v25: Scalar, _ v26: Scalar, _ v27: Scalar, _ v28: Scalar, _ v29: Scalar, _ v30: Scalar, _ v31: Scalar) {
        lowHalf = SIMD16<Scalar>(v0, v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13, v14, v15)
        highHalf = SIMD16<Scalar>(v16, v17, v18, v19, v20, v21, v22, v23, v24, v25, v26, v27, v28, v29, v30, v31)
    }
    var evenHalf: SIMD16<Scalar> {
        get { return SIMD16<Scalar>.__made { self[$0 * 2] } }
        set {
            for i in 0..<16 {
                self[i * 2] = newValue[i]
            }
        }
    }
    var oddHalf: SIMD16<Scalar> {
        get { return SIMD16<Scalar>.__made { self[$0 * 2 + 1] } }
        set {
            for i in 0..<16 {
                self[i * 2 + 1] = newValue[i]
            }
        }
    }
    subscript(_ index: Int) -> Scalar {
        get { return index < 16 ? lowHalf[index] : highHalf[index - 16] }
        set {
            if index < 16 {
                lowHalf[index] = newValue
            } else {
                highHalf[index - 16] = newValue
            }
        }
    }
}
struct SIMD64<Scalar: SIMDScalar>: SIMD {
    var lowHalf: SIMD32<Scalar>
    var highHalf: SIMD32<Scalar>
    static var scalarCount: Int { return 64 }
    init() {
        lowHalf = SIMD32<Scalar>()
        highHalf = SIMD32<Scalar>()
    }
    init(lowHalf: SIMD32<Scalar>, highHalf: SIMD32<Scalar>) {
        self.lowHalf = lowHalf
        self.highHalf = highHalf
    }
    init(_ v0: Scalar, _ v1: Scalar, _ v2: Scalar, _ v3: Scalar, _ v4: Scalar, _ v5: Scalar, _ v6: Scalar, _ v7: Scalar, _ v8: Scalar, _ v9: Scalar, _ v10: Scalar, _ v11: Scalar, _ v12: Scalar, _ v13: Scalar, _ v14: Scalar, _ v15: Scalar, _ v16: Scalar, _ v17: Scalar, _ v18: Scalar, _ v19: Scalar, _ v20: Scalar, _ v21: Scalar, _ v22: Scalar, _ v23: Scalar, _ v24: Scalar, _ v25: Scalar, _ v26: Scalar, _ v27: Scalar, _ v28: Scalar, _ v29: Scalar, _ v30: Scalar, _ v31: Scalar, _ v32: Scalar, _ v33: Scalar, _ v34: Scalar, _ v35: Scalar, _ v36: Scalar, _ v37: Scalar, _ v38: Scalar, _ v39: Scalar, _ v40: Scalar, _ v41: Scalar, _ v42: Scalar, _ v43: Scalar, _ v44: Scalar, _ v45: Scalar, _ v46: Scalar, _ v47: Scalar, _ v48: Scalar, _ v49: Scalar, _ v50: Scalar, _ v51: Scalar, _ v52: Scalar, _ v53: Scalar, _ v54: Scalar, _ v55: Scalar, _ v56: Scalar, _ v57: Scalar, _ v58: Scalar, _ v59: Scalar, _ v60: Scalar, _ v61: Scalar, _ v62: Scalar, _ v63: Scalar) {
        lowHalf = SIMD32<Scalar>(v0, v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13, v14, v15, v16, v17, v18, v19, v20, v21, v22, v23, v24, v25, v26, v27, v28, v29, v30, v31)
        highHalf = SIMD32<Scalar>(v32, v33, v34, v35, v36, v37, v38, v39, v40, v41, v42, v43, v44, v45, v46, v47, v48, v49, v50, v51, v52, v53, v54, v55, v56, v57, v58, v59, v60, v61, v62, v63)
    }
    var evenHalf: SIMD32<Scalar> {
        get { return SIMD32<Scalar>.__made { self[$0 * 2] } }
        set {
            for i in 0..<32 {
                self[i * 2] = newValue[i]
            }
        }
    }
    var oddHalf: SIMD32<Scalar> {
        get { return SIMD32<Scalar>.__made { self[$0 * 2 + 1] } }
        set {
            for i in 0..<32 {
                self[i * 2 + 1] = newValue[i]
            }
        }
    }
    subscript(_ index: Int) -> Scalar {
        get { return index < 32 ? lowHalf[index] : highHalf[index - 32] }
        set {
            if index < 32 {
                lowHalf[index] = newValue
            } else {
                highHalf[index - 32] = newValue
            }
        }
    }
}
extension SIMD2 where Scalar: FixedWidthInteger {
    init<Other: FixedWidthInteger>(truncatingIfNeeded other: SIMD2<Other>) {
        self.init()
        for i in 0..<2 {
            self[i] = Scalar(truncatingIfNeeded: other[i])
        }
    }
}
extension SIMD3 where Scalar: FixedWidthInteger {
    init<Other: FixedWidthInteger>(truncatingIfNeeded other: SIMD3<Other>) {
        self.init()
        for i in 0..<3 {
            self[i] = Scalar(truncatingIfNeeded: other[i])
        }
    }
}
extension SIMD4 where Scalar: FixedWidthInteger {
    init<Other: FixedWidthInteger>(truncatingIfNeeded other: SIMD4<Other>) {
        self.init()
        for i in 0..<4 {
            self[i] = Scalar(truncatingIfNeeded: other[i])
        }
    }
}
extension SIMD8 where Scalar: FixedWidthInteger {
    init<Other: FixedWidthInteger>(truncatingIfNeeded other: SIMD8<Other>) {
        self.init()
        for i in 0..<8 {
            self[i] = Scalar(truncatingIfNeeded: other[i])
        }
    }
}
extension SIMD16 where Scalar: FixedWidthInteger {
    init<Other: FixedWidthInteger>(truncatingIfNeeded other: SIMD16<Other>) {
        self.init()
        for i in 0..<16 {
            self[i] = Scalar(truncatingIfNeeded: other[i])
        }
    }
}
extension SIMD32 where Scalar: FixedWidthInteger {
    init<Other: FixedWidthInteger>(truncatingIfNeeded other: SIMD32<Other>) {
        self.init()
        for i in 0..<32 {
            self[i] = Scalar(truncatingIfNeeded: other[i])
        }
    }
}
extension SIMD64 where Scalar: FixedWidthInteger {
    init<Other: FixedWidthInteger>(truncatingIfNeeded other: SIMD64<Other>) {
        self.init()
        for i in 0..<64 {
            self[i] = Scalar(truncatingIfNeeded: other[i])
        }
    }
}
