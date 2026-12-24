/**
  Function combinators for `StdlibFp.Function` (`Fn`, `Fun`).

  Conventions:
  - Combinators that construct a new function (`const`, `flip`, `complement`, `on`, `applyWhen`,
    `compose`, `andThen`, `andThen3`, `andThen4`, `flow`, `flow3`, `flow4`, `pipe`, `pipe3`, `pipe4`)
    use 2-step staged arrows so they can be passed directly to higher-order functions without `_`
    placeholders (for example `Array.map(xs, compose(f, g))` or `Array.toSorted(xs, on(Int.compare, fst))`).
  - `compose(f, g)` follows Haskell `(.)` right-to-left order (`x => f(g(x))`).
  - `andThen(f, g)` (aliased as `flow` and `pipe`) composes left-to-right (`x => g(f(x))`).
    When composing two functions without immediately invoking the result, prefer pipe-first (`f->andThen(g)`).
    For fixed-arity `andThen3`/`andThen4`, call them directly (`andThen3(f, g, h)`) so all stages stay together.
*/

/**
  `id(x)` returns its argument unchanged.

  @param {'a} x - The input value.
  @return {'a} - The same value `x`.
*/
external id: 'a => 'a = "%identity"

/**
  `coerce(x)` is an alias for `TableclothFun.identity`, returning its argument unchanged.

  @param {'a} x - The input value.
  @return {'a} - The same value `x`.
*/
let coerce: 'a => 'a

/**
  `eq(x, y)` checks referential/strict equality (`===`) between two values.

  @param {'a} x - The first value.
  @param {'a} y - The second value.
  @return {bool} - `true` if `x === y`, `false` otherwise.
*/
let eq: ('a, 'a) => bool

/**
  `const(a)` returns a function that ignores its argument and always returns `a`.

  @param {'a} a - The value to return.
  @return {'b => 'a} - A constant function returning `a`.
*/
let const: 'a => 'b => 'a

/**
  `flip(f)` returns a binary function with `f`'s two parameters swapped.

  @param {('a, 'b) => 'c} f - The binary function to flip.
  @return {('b, 'a) => 'c} - A function calling `f(a, b)` when given `(b, a)`.
*/
let flip: (('a, 'b) => 'c) => ('b, 'a) => 'c

/**
  `complement(predicate)` returns a predicate that negates `predicate(x)`.

  @param {'a => bool} predicate - The predicate function to negate.
  @return {'a => bool} - The negated predicate.
*/
let complement: ('a => bool) => 'a => bool

/**
  `on(b, u)` returns a binary function `(x, y) => b(u(x), u(y))`.

  Typical usage: `Array.toSorted(pairs, on(Int.compare, fst))`.

  @param {('b, 'b) => 'c} b - The binary combining function.
  @param {'a => 'b} u - The unary projection function.
  @return {('a, 'a) => 'c} - The projected binary function.
*/
let on: (('b, 'b) => 'c, 'a => 'b) => ('a, 'a) => 'c

/**
  `applyWhen(condition, f)` returns a function that applies `f` when `condition` is `true`,
  and returns its input unchanged otherwise.

  @param {bool} condition - Whether to apply `f`.
  @param {'a => 'a} f - The function to conditionally apply.
  @return {'a => 'a} - The conditional transformation.
*/
let applyWhen: (bool, 'a => 'a) => 'a => 'a

/**
  `compose(f, g)` composes `f` and `g` right-to-left (Haskell `(.)`), returning `x => f(g(x))`.

  @param {'b => 'c} f - The outer function applied second.
  @param {'a => 'b} g - The inner function applied first.
  @return {'a => 'c} - The composed function.
*/
let compose: ('b => 'c, 'a => 'b) => 'a => 'c

/**
  `andThen(f, g)` composes `f` and `g` left-to-right, returning `x => g(f(x))`.

  @param {'a => 'b} f - The first function to apply.
  @param {'b => 'c} g - The second function to apply.
  @return {'a => 'c} - The composed function.
*/
let andThen: ('a => 'b, 'b => 'c) => 'a => 'c

/**
  `andThen3(f, g, h)` composes three functions left-to-right, returning `x => h(g(f(x)))`.

  @param {'a => 'b} f - The first function to apply.
  @param {'b => 'c} g - The second function to apply.
  @param {'c => 'd} h - The third function to apply.
  @return {'a => 'd} - The composed function.
*/
let andThen3: ('a => 'b, 'b => 'c, 'c => 'd) => 'a => 'd

/**
  `andThen4(f, g, h, i)` composes four functions left-to-right, returning `x => i(h(g(f(x))))`.

  @param {'a => 'b} f - The first function to apply.
  @param {'b => 'c} g - The second function to apply.
  @param {'c => 'd} h - The third function to apply.
  @param {'d => 'e} i - The fourth function to apply.
  @return {'a => 'e} - The composed function.
*/
let andThen4: ('a => 'b, 'b => 'c, 'c => 'd, 'd => 'e) => 'a => 'e

/**
  `flow(f, g)` is an alias for `andThen(f, g)`, composing left-to-right (`x => g(f(x))`).
*/
let flow: ('a => 'b, 'b => 'c) => 'a => 'c

/**
  `flow3(f, g, h)` is an alias for `andThen3(f, g, h)`, composing left-to-right (`x => h(g(f(x)))`).
*/
let flow3: ('a => 'b, 'b => 'c, 'c => 'd) => 'a => 'd

/**
  `flow4(f, g, h, i)` is an alias for `andThen4(f, g, h, i)`, composing left-to-right (`x => i(h(g(f(x))))`).
*/
let flow4: ('a => 'b, 'b => 'c, 'c => 'd, 'd => 'e) => 'a => 'e

/**
  `pipe(f, g)` is an alias for `andThen(f, g)`, composing left-to-right (`x => g(f(x))`).
*/
let pipe: ('a => 'b, 'b => 'c) => 'a => 'c

/**
  `pipe3(f, g, h)` is an alias for `andThen3(f, g, h)`, composing left-to-right (`x => h(g(f(x)))`).
*/
let pipe3: ('a => 'b, 'b => 'c, 'c => 'd) => 'a => 'd

/**
  `pipe4(f, g, h, i)` is an alias for `andThen4(f, g, h, i)`, composing left-to-right (`x => i(h(g(f(x))))`).
*/
let pipe4: ('a => 'b, 'b => 'c, 'c => 'd, 'd => 'e) => 'a => 'e
