extension Decimal: Encodable, Decodable {
    init(from decoder: any Decoder) throws {
        let reader = __jsonReader(decoder)
        guard case .number(let text) = reader.value, let value = Decimal(string: text) else {
            throw reader.mismatch(Decimal.self, "Decimal")
        }
        self = value
    }
    func encode(to encoder: any Encoder) throws {
        let node = __jsonNode(encoder)
        node.kind = 1
        node.text = description
    }
}
