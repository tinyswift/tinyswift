extension URL: Encodable, Decodable {
    init(from decoder: any Decoder) throws {
        let text = try String(from: decoder)
        guard let url = URL(string: text) else {
            throw DecodingError.dataCorrupted(
                DecodingError.Context(codingPath: decoder.codingPath, debugDescription: "Invalid URL string."))
        }
        self = url
    }
    func encode(to encoder: any Encoder) throws {
        try absoluteString.encode(to: encoder)
    }
}
