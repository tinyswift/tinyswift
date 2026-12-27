// Package archives: plain tar files (the POSIX ustar format) that hold
// regular files only, and their checksums. The same files always give the
// same bytes. Ported from src/tar.rs and src/sha256.rs.

struct ArchiveFile {
    // With `/` separators.
    let path: String
    let data: [UInt8]
}

let blockSize = 512

// Whether `path` stays inside the directory it is unpacked in, on every
// system: relative, and without `..`, drive letters or backslashes. It looks
// at bytes, because a `/` with an accent is one character and still a `/`.
func isSafePath(_ path: String) -> Bool {
    for u in path.unicodeScalars where u.value < 32 || (u.value >= 127 && u.value < 160) {
        return false
    }
    var part: [UInt8] = []
    for b in Array(path.utf8) + [47] {
        if b == 47 {
            if part.isEmpty || part == [46] || part == [46, 46] {
                return false
            }
            part = []
        } else if b == 92 || b == 58 {
            return false
        } else {
            part.append(b)
        }
    }
    return true
}

// `n` in octal, with `width` digits.
func octalDigits(_ n: Int, _ width: Int) -> [UInt8] {
    var out = [UInt8](repeating: 48, count: width)
    var rest = n
    for i in 0..<width {
        out[width - 1 - i] = UInt8(48 + rest % 8)
        rest /= 8
    }
    return out
}

// Where a path of more than 100 bytes is split into a prefix and a name, or
// nil if it is too long.
func splitLongPath(_ path: [UInt8]) -> Int? {
    for i in 0..<path.count where path[i] == 47 {
        if i <= 155 && path.count - i - 1 <= 100 {
            return i
        }
    }
    return nil
}

func packArchive(_ files: [ArchiveFile]) throws -> [UInt8] {
    var out: [UInt8] = []
    for f in files {
        if !isSafePath(f.path) {
            throw UsageError(message: "cannot put '\(f.path)' in a package archive")
        }
        var name = Array(f.path.utf8)
        var prefix: [UInt8] = []
        if name.count > 100 {
            guard let k = splitLongPath(name) else {
                throw UsageError(message: "the path '\(f.path)' is too long for a package archive")
            }
            prefix = Array(name[0..<k])
            name = Array(name[(k + 1)...])
        }
        var h = [UInt8](repeating: 0, count: blockSize)
        func put(_ bytes: [UInt8], _ at: Int) {
            for i in 0..<bytes.count {
                h[at + i] = bytes[i]
            }
        }
        put(name, 0)
        put(octalDigits(0o644, 7), 100)
        put(octalDigits(0, 7), 108)
        put(octalDigits(0, 7), 116)
        put(octalDigits(f.data.count, 11), 124)
        put(octalDigits(0, 11), 136)
        h[156] = 48
        put(Array("ustar".utf8), 257)
        put([48, 48], 263)
        put(prefix, 345)
        put(octalDigits(headerSum(h), 6) + [0, 32], 148)
        out += h
        out += f.data
        while out.count % blockSize != 0 {
            out.append(0)
        }
    }
    return out + [UInt8](repeating: 0, count: 2 * blockSize)
}

// The sum of a header's bytes, with the checksum field as spaces.
func headerSum(_ h: [UInt8]) -> Int {
    var sum = 0
    for i in 0..<h.count {
        sum += i >= 148 && i < 156 ? 32 : Int(h[i])
    }
    return sum
}

// The text of a header's field, up to a zero byte, or nil if it is not
// UTF-8.
func fieldText(_ h: [UInt8], _ from: Int, _ to: Int) -> String? {
    var bytes: [UInt8] = []
    for i in from..<to {
        if h[i] == 0 {
            break
        }
        bytes.append(h[i])
    }
    let text = String(decoding: bytes, as: UTF8.self)
    return Array(text.utf8) == bytes ? text : nil
}

func fieldNumber(_ h: [UInt8], _ from: Int, _ to: Int) -> Int? {
    guard let text = fieldText(h, from, to) else {
        return nil
    }
    guard let n = Int(text.trimmingCharacters(in: .whitespaces), radix: 8), n >= 0 else {
        return nil
    }
    return n
}

// The files of an archive. Anything but regular files with safe paths
// (links, devices, `../x`) is an error.
func unpackArchive(_ archive: [UInt8]) throws -> [ArchiveFile] {
    let damaged = UsageError(message: "the archive is damaged")
    var files: [ArchiveFile] = []
    var at = 0
    while true {
        if at + blockSize > archive.count {
            throw damaged
        }
        let h = Array(archive[at..<(at + blockSize)])
        if h.allSatisfy({ $0 == 0 }) {
            return files
        }
        guard let sum = fieldNumber(h, 148, 156), sum == headerSum(h), let name = fieldText(h, 0, 100),
            let prefix = fieldText(h, 345, 500)
        else {
            throw damaged
        }
        let path = prefix.isEmpty ? name : prefix + "/" + name
        if h[156] != 48 && h[156] != 0 {
            throw UsageError(message: "the archive has '\(path)', which is not a regular file")
        }
        if !isSafePath(path) || files.contains(where: { $0.path == path }) {
            throw UsageError(message: "the archive has an invalid path '\(path)'")
        }
        at += blockSize
        guard let size = fieldNumber(h, 124, 136), size <= archive.count - at else {
            throw damaged
        }
        files.append(ArchiveFile(path: path, data: Array(archive[at..<(at + size)])))
        at += (size + blockSize - 1) / blockSize * blockSize
    }
}

// Writes `files` under `dir`.
func writeFiles(_ files: [ArchiveFile], _ dir: String) throws {
    for f in files {
        let path = joinPath(dir, f.path)
        if !makeDirectory(parentPath(path) ?? ".") || !writeBytes(path, f.data) {
            throw UsageError(message: "cannot write '\(path)'")
        }
    }
}

// SHA-256 (FIPS 180-4).

let roundConstants: [UInt32] = [
    0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5, 0xd807aa98,
    0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174, 0xe49b69c1, 0xefbe4786,
    0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da, 0x983e5152, 0xa831c66d, 0xb00327c8,
    0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967, 0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13,
    0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85, 0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819,
    0xd6990624, 0xf40e3585, 0x106aa070, 0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a,
    0x5b9cca4f, 0x682e6ff3, 0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7,
    0xc67178f2,
]

// The SHA-256 digest of `data`, in lowercase hexadecimal.
func sha256(_ data: [UInt8]) -> String {
    var state: [UInt32] = [
        0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a, 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19,
    ]
    let whole = data.count / 64 * 64
    // The last bytes, a 1 bit, zeros, and the length in bits.
    var tail = Array(data[whole...])
    tail.append(0x80)
    while tail.count % 64 != 56 {
        tail.append(0)
    }
    let bits = data.count * 8
    for i in 0..<8 {
        tail.append(UInt8((bits >> (56 - 8 * i)) & 0xff))
    }
    let constants = roundConstants
    var w = [UInt32](repeating: 0, count: 64)
    for at in stride(from: 0, to: whole, by: 64) {
        compressBlock(&state, data, at, &w, constants)
    }
    for at in stride(from: 0, to: tail.count, by: 64) {
        compressBlock(&state, tail, at, &w, constants)
    }
    let digits = Array("0123456789abcdef")
    var out = ""
    for s in state {
        for i in 0..<8 {
            out.append(digits[Int((s >> UInt32(28 - 4 * i)) & 15)])
        }
    }
    return out
}

func rotateRight(_ x: UInt32, _ n: UInt32) -> UInt32 {
    return (x >> n) | (x << (32 - n))
}

// Works the 64 bytes of `data` at `from` into `state`. `w` is room to work
// in.
func compressBlock(
    _ state: inout [UInt32], _ data: [UInt8], _ from: Int, _ w: inout [UInt32], _ constants: [UInt32]
) {
    for i in 0..<16 {
        let k = from + 4 * i
        let high = UInt32(data[k]) << 24 | UInt32(data[k + 1]) << 16
        w[i] = high | UInt32(data[k + 2]) << 8 | UInt32(data[k + 3])
    }
    for i in 16..<64 {
        let x = w[i - 15]
        let y = w[i - 2]
        let s0 = rotateRight(x, 7) ^ rotateRight(x, 18) ^ (x >> 3)
        let s1 = rotateRight(y, 17) ^ rotateRight(y, 19) ^ (y >> 10)
        w[i] = w[i - 16] &+ s0 &+ w[i - 7] &+ s1
    }
    var a = state[0]
    var b = state[1]
    var c = state[2]
    var d = state[3]
    var e = state[4]
    var f = state[5]
    var g = state[6]
    var h = state[7]
    for i in 0..<64 {
        let s1 = rotateRight(e, 6) ^ rotateRight(e, 11) ^ rotateRight(e, 25)
        let choice = (e & f) ^ (~e & g)
        let t1 = h &+ s1 &+ choice &+ constants[i] &+ w[i]
        let s0 = rotateRight(a, 2) ^ rotateRight(a, 13) ^ rotateRight(a, 22)
        let majority = (a & b) ^ (a & c) ^ (b & c)
        h = g
        g = f
        f = e
        e = d &+ t1
        d = c
        c = b
        b = a
        a = t1 &+ s0 &+ majority
    }
    state[0] = state[0] &+ a
    state[1] = state[1] &+ b
    state[2] = state[2] &+ c
    state[3] = state[3] &+ d
    state[4] = state[4] &+ e
    state[5] = state[5] &+ f
    state[6] = state[6] &+ g
    state[7] = state[7] &+ h
}
