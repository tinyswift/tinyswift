// A small replacement for the TestsUtils module of the Swift project's
// benchmarks, for building them with tinyswift. scripts/swift-bench.py adds
// it to each benchmark.

public enum BenchmarkCategory {
    case validation, api, Array, String, Dictionary, Codable, Set, Data, IndexPath, SIMD, sdk
    case runtime, refcount, metadata, abstraction, safetychecks, exceptions, bridging, concurrency
    case existential, cxxInterop, exclusivity, differentiation, algorithm, miniapplication, regression
    case unstable, cpubench, skip
}

public struct BenchmarkInfo {
    public let name: String
    public let runFunction: (Int) -> Void
    public let setUpFunction: (() -> Void)?
    public let tearDownFunction: (() -> Void)?

    public init(
        name: String, runFunction: @escaping (Int) -> Void, tags: [BenchmarkCategory],
        setUpFunction: (() -> Void)? = nil, tearDownFunction: (() -> Void)? = nil, legacyFactor: Int? = nil
    ) {
        self.name = name
        self.runFunction = runFunction
        self.setUpFunction = setUpFunction
        self.tearDownFunction = tearDownFunction
    }
}

public struct LFSR {
    private var lfsr: UInt32 = 0xb789_78e7

    public init() {}

    private mutating func shift() {
        lfsr = (lfsr >> 1) ^ (UInt32(truncatingIfNeeded: 0 - Int32(lfsr & 1)) & 0xD000_0001)
    }

    public mutating func next() -> Int64 {
        var result: UInt32 = 0
        for _ in 0..<32 {
            result = (result << 1) | (lfsr & 1)
            shift()
        }
        return Int64(result)
    }
}

var lfsrRandomGenerator = LFSR()

public func SRand() {
    lfsrRandomGenerator = LFSR()
}

public func Random() -> Int64 {
    return lfsrRandomGenerator.next()
}

public struct SplitMix64 {
    private var state: UInt64

    public init(seed: UInt64) {
        self.state = seed
    }

    public mutating func next() -> UInt64 {
        state &+= 0x9e37_79b9_7f4a_7c15
        var z = state
        z = (z ^ (z >> 30)) &* 0xbf58_476d_1ce4_e5b9
        z = (z ^ (z >> 27)) &* 0x94d0_49bb_1331_11eb
        return z ^ (z >> 31)
    }
}

public func check(_ resultsMatch: Bool) {
    if !resultsMatch {
        fatalError("incorrect result")
    }
}

public func CheckResults(_ resultsMatch: Bool) {
    check(resultsMatch)
}

public func autoreleasepool<Result>(invoking body: () throws -> Result) rethrows -> Result {
    return try body()
}

// What the optimizer must not see through reads this.
var opaqueCount = 0

@inline(never)
public func getFalse() -> Bool {
    return opaqueCount != 0
}

public func False() -> Bool {
    return getFalse()
}

public protocol SomeProtocol {
    func getValue() -> Int
}

struct MyStruct: SomeProtocol {
    func getValue() -> Int {
        return 1
    }
}

public func someProtocolFactory() -> any SomeProtocol {
    return MyStruct()
}

@inline(never)
public func blackHole<T>(_ x: T) {}

@inline(never)
public func identity<T>(_ x: T) -> T {
    return x
}

@inline(never)
public func getInt(_ x: Int) -> Int {
    return x
}

@inline(never)
public func getString(_ s: String) -> String {
    return s
}
