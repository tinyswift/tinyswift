// `Data` as a collection, for programs that name it.
extension Data: RandomAccessCollection, MutableCollection, RangeReplaceableCollection {
    typealias SubSequence = Data
    init<S: Sequence>(_ elements: S) where S.Element == UInt8 {
        self.init()
        for x in elements {
            __bytes.append(x)
        }
    }
    func makeIterator() -> __SliceIterator<UInt8> {
        return __bytes.makeIterator()
    }
    mutating func append<S: Sequence>(contentsOf elements: S) where S.Element == UInt8 {
        for x in elements {
            __bytes.append(x)
        }
    }
    mutating func replaceSubrange<C: Collection>(_ bounds: Range<Int>, with elements: C) where C.Element == UInt8 {
        var bytes: [UInt8] = []
        for x in elements {
            bytes.append(x)
        }
        replaceSubrange(bounds, with: Data(bytes))
    }
}
