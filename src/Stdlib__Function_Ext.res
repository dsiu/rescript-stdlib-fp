external id: 'a => 'a = "%identity"

let coerce = TableclothFun.identity

let eq: ('a, 'a) => bool = (x, y) => x === y

let const: 'a => 'b => 'a = a => _ => a

let flip: (('a, 'b) => 'c) => ('b, 'a) => 'c = f => (b, a) => f(a, b)

let complement: ('a => bool) => 'a => bool = predicate => x => !predicate(x)

let on: (('b, 'b) => 'c, 'a => 'b) => ('a, 'a) => 'c = (b, u) => (x, y) => b(u(x), u(y))

let applyWhen: (bool, 'a => 'a) => 'a => 'a = (condition, f) => x => condition ? f(x) : x

let compose: ('b => 'c, 'a => 'b) => 'a => 'c = (f, g) => x => f(g(x))

let andThen: ('a => 'b, 'b => 'c) => 'a => 'c = (f, g) => x => g(f(x))

let andThen3: ('a => 'b, 'b => 'c, 'c => 'd) => 'a => 'd = (f, g, h) => x => h(g(f(x)))

let andThen4: ('a => 'b, 'b => 'c, 'c => 'd, 'd => 'e) => 'a => 'e = (f, g, h, i) =>
  x => i(h(g(f(x))))

let flow = andThen
let flow3 = andThen3
let flow4 = andThen4

let pipe = andThen
let pipe3 = andThen3
let pipe4 = andThen4
