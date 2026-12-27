func f(_ r: RawSpan) { print(r.byteCount); let g = { print(r.byteCount) }; g() }
f([1].span.bytes)
