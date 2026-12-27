func f() {
    let xs = [1, 2, 3, 4, 5]
    let s = xs.span
    let t = s.extracting(1..<3)
    print(t.count, t[0], s.extracting(first: 2).count, s.extracting(last: 2)[0], s.extracting(droppingFirst: 1)[0], s.extracting(droppingLast: 1).count)
    print(s.extracting(first: 99).count, s.extracting(2...)[0], s.indices(of: t) as Any)
    print(s[unchecked: 2])
}
f()
