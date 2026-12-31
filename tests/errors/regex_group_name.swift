// expect-error: 2:22: cannot parse regular expression: group named 'a' already exists
let r = #/(?<a>x)(?<a>y)/#
