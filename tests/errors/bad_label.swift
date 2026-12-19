func area(width w: Int, height h: Int) -> Int { return w * h }
print(area(w: 1, h: 2))
// expect-error: 2:7: no 'area' accepts the argument labels '(w:h:)'
