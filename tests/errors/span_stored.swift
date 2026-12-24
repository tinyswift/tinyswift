// expect-error: 3:15: stored property 'view' of 'Escapable'-conforming struct 'Reader' has non-Escapable type 'Span<UInt8>'
struct Reader {
    var view: Span<UInt8>
}
