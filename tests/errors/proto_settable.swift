// expect-error: 5:8: type 'Fixed' does not conform to protocol 'Counter'
protocol Counter {
    var count: Int { get set }
}
struct Fixed: Counter {
    let count = 3
}
