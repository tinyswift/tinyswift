// Host names and IP addresses.

/// `"::1"`, `"fe80::1:2"` or `"2001:db8:0:0:0:0:0:1"` as sixteen bytes
/// (`::` stands for a run of zero groups; a last part may be an IPv4
/// address, as in `"::ffff:10.0.0.1"`), or nil.
public func parseIPv6(_ text: String) -> [UInt8]? {
    // Split at `::`.
    var halves: [String] = [""]
    var previous: Character = " "
    for c in text {
        if c == ":" && previous == ":" {
            halves[halves.count - 1] = String(halves[halves.count - 1].dropLast())
            halves.append("")
            previous = " "
            continue
        }
        halves[halves.count - 1].append(c)
        previous = c
    }
    if halves.count > 2 {
        return nil
    }
    // The 16-bit groups before and after `::`.
    var sides: [[Int]] = []
    for (h, half) in halves.enumerated() {
        var groups: [Int] = []
        if half.isEmpty {
            sides.append(groups)
            continue
        }
        let parts = half.split(separator: ":", omittingEmptySubsequences: false)
        for (i, p) in parts.enumerated() {
            let part = String(p)
            if h == halves.count - 1 && i == parts.count - 1 && part.contains(".") {
                guard let v4 = parseIPv4(part) else {
                    return nil
                }
                groups.append(Int(v4[0]) << 8 | Int(v4[1]))
                groups.append(Int(v4[2]) << 8 | Int(v4[3]))
                continue
            }
            guard part.count >= 1, part.count <= 4, let g = Int(part, radix: 16) else {
                return nil
            }
            groups.append(g)
        }
        sides.append(groups)
    }
    var groups = sides[0]
    if sides.count == 2 {
        let zeros = 8 - sides[0].count - sides[1].count
        if zeros < 1 {
            return nil
        }
        for _ in 0..<zeros {
            groups.append(0)
        }
        groups += sides[1]
    }
    if groups.count != 8 {
        return nil
    }
    var bytes: [UInt8] = []
    for g in groups {
        bytes.append(UInt8(g >> 8))
        bytes.append(UInt8(g & 0xff))
    }
    return bytes
}

/// `"127.0.0.1"` as four bytes, or nil.
public func parseIPv4(_ text: String) -> [UInt8]? {
    let parts = text.split(separator: ".")
    if parts.count != 4 {
        return nil
    }
    var bytes: [UInt8] = []
    for p in parts {
        guard let n = Int(String(p)), n >= 0, n <= 255 else {
            return nil
        }
        bytes.append(UInt8(n))
    }
    return bytes
}

/// The IPv4 address of `host` (a name, or an address in dots), from the
/// system's resolver, or nil.
public func resolveIPv4(_ host: String) -> [UInt8]? {
    return parseIPv4(host) ?? lookUp(host, family: 2)
}

/// An address of `host`: an IPv4 address (4 bytes) or an IPv6 one (16),
/// written out or from the system's resolver (which is asked for IPv4
/// first, so `localhost` is 127.0.0.1), or nil.
public func resolveAddress(_ host: String) -> [UInt8]? {
    if let ip = parseIPv4(host) ?? parseIPv6(host) {
        return ip
    }
    return lookUp(host, family: 2) ?? lookUp(host, family: 0)
}
