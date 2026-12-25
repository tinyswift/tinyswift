struct Series {
    var name: UnsafePointer<Int8>
    var values: UnsafeMutablePointer<Int32>
    var count: Int64
}

@_extern(c) func make_series() -> UnsafeMutablePointer<Series>
@_extern(c) func series_sum(_ s: UnsafePointer<Series>) -> Int64
@_extern(c) func series_count(_ s: Series) -> Int64
@_extern(c) func total_length(_ words: UnsafeMutablePointer<UnsafeMutablePointer<Int8>>, _ n: Int64) -> Int64
@_extern(c) func first_word(_ out: UnsafeMutablePointer<UnsafePointer<Int8>>)
@_extern(c) func find(_ xs: UnsafeMutablePointer<Int32>, _ n: Int64, _ v: Int32) -> UnsafeMutablePointer<Int32>?
@_extern(c) func length(_ s: UnsafePointer<Int8>?) -> Int64

func cString(_ s: String) -> UnsafeMutablePointer<Int8> {
    let bytes = Array(s.utf8)
    let p = UnsafeMutablePointer<Int8>.allocate(capacity: bytes.count + 1)
    for (i, b) in bytes.enumerated() {
        p[i] = Int8(truncatingIfNeeded: b)
    }
    p[bytes.count] = 0
    return p
}

func text(_ p: UnsafePointer<Int8>) -> String {
    var bytes: [UInt8] = []
    var i = 0
    while p[i] != 0 {
        bytes.append(UInt8(truncatingIfNeeded: p[i]))
        i += 1
    }
    return String(decoding: bytes, as: UTF8.self)
}

// Memory C owns, holding pointers.
let s = make_series()
print(text(s.pointee.name), s.pointee.count, s.pointee.values[2])
s.pointee.values[0] = 10
print(series_sum(UnsafePointer(s)), series_count(s.pointee))

// Memory tinyswift owns, holding pointers, read by C.
let values = UnsafeMutablePointer<Int32>.allocate(capacity: 2)
values[0] = 1
values[1] = 2
let name = cString("ab")
let mine = UnsafeMutablePointer<Series>.allocate(capacity: 1)
mine.pointee = Series(name: UnsafePointer(name), values: values, count: 2)
print(series_sum(UnsafePointer(mine)), series_count(mine.pointee))
print(text(mine.pointee.name), mine.pointee.values[1])

// Pointers to pointers.
let words = UnsafeMutablePointer<UnsafeMutablePointer<Int8>>.allocate(capacity: 3)
words[0] = cString("one")
words[1] = cString("three")
words[2] = name
print(total_length(words, 3), text(UnsafePointer(words[1])))
let out = UnsafeMutablePointer<UnsafePointer<Int8>>.allocate(capacity: 1)
out[0] = UnsafePointer(name)
first_word(out)
print(text(out[0]))

// Nullable typed pointers.
if let p = find(values, 2, 2) {
    print("found", p.pointee)
}
print(find(values, 2, 7) == nil, length(nil), length(UnsafePointer(name)))
