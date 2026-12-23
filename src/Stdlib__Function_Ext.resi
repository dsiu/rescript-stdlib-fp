/**
  `id(x)` returns its argument unchanged.

  @param {'a} x - The input value.
  @return {'a} - The same value `x`.
*/
let id: 'a => 'a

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
  `const(a, b)` always returns its first argument, ignoring the second.

  @param {'a} a - The value to return.
  @param {'b} b - The ignored value.
  @return {'a} - The first argument `a`.
*/
let const: ('a, 'b) => 'a

/**
  `complement(predicate, x)` negates the boolean result of applying `predicate` to `x`.

  @param {'a => bool} predicate - The predicate function to negate.
  @param {'a} x - The value to test.
  @return {bool} - The negated boolean result.
*/
let complement: ('a => bool, 'a) => bool

/**
  `on(b, u, x, y)` applies the unary function `u` to both `x` and `y`, then combines the results with the binary function `b`.

  @param {('b, 'b) => 'c} b - The binary combining function.
  @param {'a => 'b} u - The unary projection function.
  @param {'a} x - The first input value.
  @param {'a} y - The second input value.
  @return {'c} - The result of `b(u(x), u(y))`.
*/
let on: (('b, 'b) => 'c, 'a => 'b, 'a, 'a) => 'c

/**
  `applyWhen(condition, f, x)` applies `f` to `x` if `condition` is `true`, otherwise returns `x` unchanged.

  @param {bool} condition - Whether to apply `f`.
  @param {'a => 'a} f - The function to conditionally apply.
  @param {'a} x - The input value.
  @return {'a} - `f(x)` if `condition` is `true`, otherwise `x`.
*/
let applyWhen: (bool, 'a => 'a, 'a) => 'a

/**
  `composeU(f, g, x)` composes `f` and `g` left-to-right, computing `g(f(x))`.

  @param {'a => 'b} f - The first function to apply.
  @param {'b => 'c} g - The second function to apply.
  @param {'a} x - The input value.
  @return {'c} - The result of `g(f(x))`.
*/
let composeU: ('a => 'b, 'b => 'c, 'a) => 'c

/**
  `compose(f, g, x)` composes `f` and `g` left-to-right, computing `g(f(x))`.

  @param {'a => 'b} f - The first function to apply.
  @param {'b => 'c} g - The second function to apply.
  @param {'a} x - The input value.
  @return {'c} - The result of `g(f(x))`.
*/
let compose: ('a => 'b, 'b => 'c, 'a) => 'c

/**
  `composeRight(f, g, x)` composes `f` and `g` right-to-left, computing `f(g(x))`.

  @param {'a => 'a} f - The outer function to apply second.
  @param {'a => 'a} g - The inner function to apply first.
  @param {'a} x - The input value.
  @return {'a} - The result of `f(g(x))`.
*/
let composeRight: ('a => 'a, 'a => 'a, 'a) => 'a

/**
  `compose3(f, g, h, x)` composes three functions left-to-right, computing `h(g(f(x)))`.

  @param {'a => 'b} f - The first function to apply.
  @param {'b => 'c} g - The second function to apply.
  @param {'c => 'd} h - The third function to apply.
  @param {'a} x - The input value.
  @return {'d} - The result of `h(g(f(x)))`.
*/
let compose3: ('a => 'b, 'b => 'c, 'c => 'd, 'a) => 'd

/**
  `compose4(f, g, h, i, x)` composes four functions left-to-right, computing `i(h(g(f(x))))`.

  @param {'a => 'b} f - The first function to apply.
  @param {'b => 'c} g - The second function to apply.
  @param {'c => 'd} h - The third function to apply.
  @param {'d => 'e} i - The fourth function to apply.
  @param {'a} x - The input value.
  @return {'e} - The result of `i(h(g(f(x))))`.
*/
let compose4: ('a => 'b, 'b => 'c, 'c => 'd, 'd => 'e, 'a) => 'e
