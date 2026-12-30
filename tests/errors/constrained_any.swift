// expect-error: 7:28: cannot convert value of type 'One' to specified type 'any Store<String>'
protocol Store<Item> {
    associatedtype Item
    var first: Item { get }
}
struct One: Store { var first: Int }
let s: any Store<String> = One(first: 1)
