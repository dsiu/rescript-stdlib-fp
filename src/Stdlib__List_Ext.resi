/**
  List extensions for `StdlibFp.List`.

  Conventions:
  - Data-first, uncurried functions designed for ReScript pipe-first (`->`).
  - Unlabeled primary callbacks; labels are used only to disambiguate same-type parameters.
  - Callback order for folds: `reduce` / `reduceReverse` follow ReScript Stdlib `(acc, item)`.
    `foldLeft0` passes `(acc, item)`. `foldRight0` follows Haskell/OCaml `(item, acc)`.
*/

/**
  `listToOption(xs)` returns the first element of a list as an option.

  @param {list<'a>} xs - The list to inspect.
  @return {option<'a>} - `Some` with the head element, or `None` if the list is empty.
*/
let listToOption: list<'a> => option<'a>

/**
  `foldLeft0(xs, f)` folds a non-empty list from left to right using the first element as the initial accumulator.
  Callback `f` receives `(acc, item)`.
  Throws a JS `Error` if the list is empty.

  @param {list<'a>} xs - The non-empty list to fold.
  @param {('a, 'a) => 'a} f - The combining function `(acc, item) => nextAcc`.
  @return {'a} - The accumulated result.
*/
let foldLeft0: (list<'a>, ('a, 'a) => 'a) => 'a

/**
  `foldRight0(xs, f)` folds a non-empty list from right to left using the last element as the initial accumulator.
  Callback `f` receives `(item, acc)`, matching Haskell `foldr1` so `foldRight0(list{1, 2, 3}, (x, acc) => x - acc) == 2`.
  Contrast with `List.reduceReverse`, which passes `(acc, item)`.
  Throws a JS `Error` if the list is empty.

  @param {list<'a>} xs - The non-empty list to fold.
  @param {('a, 'a) => 'a} f - The combining function `(item, acc) => nextAcc`.
  @return {'a} - The accumulated result.
*/
let foldRight0: (list<'a>, ('a, 'a) => 'a) => 'a

/**
  `transpose(xss)` transposes the rows and columns of a list of lists.

  @param {list<list<'a>>} xss - The list of lists to transpose.
  @return {list<list<'a>>} - The transposed list of lists.
*/
let transpose: list<list<'a>> => list<list<'a>>

/**
  `zipWith(xs, ys, f)` combines two lists element-wise using `f`, stopping at the shorter list.

  @param {list<'a>} xs - The first list.
  @param {list<'b>} ys - The second list.
  @param {('a, 'b) => 'c} f - The combining function.
  @return {list<'c>} - The combined list.
*/
let zipWith: (list<'a>, list<'b>, ('a, 'b) => 'c) => list<'c>

/**
  `combinationIf2(xs, ys, f)` applies `f(x, y)` to every pair `(x, y)` from `xs` and `ys` in Cartesian order, keeping only `Some` results.

  @param {list<'a>} xs - The first list.
  @param {list<'b>} ys - The second list.
  @param {('a, 'b) => option<'c>} f - The filtering and combining function.
  @return {list<'c>} - The list of unwrapped `Some` results.
*/
let combinationIf2: (list<'a>, list<'b>, ('a, 'b) => option<'c>) => list<'c>

/**
  `combination2(xs, ys, f)` applies `f(x, y)` to every pair `(x, y)` from `xs` and `ys` in Cartesian order.

  @param {list<'a>} xs - The first list.
  @param {list<'b>} ys - The second list.
  @param {('a, 'b) => 'c} f - The combining function.
  @return {list<'c>} - The list of combined results.
*/
let combination2: (list<'a>, list<'b>, ('a, 'b) => 'c) => list<'c>

/**
  `unfold(p, g, b)` builds a list from a seed value `b` by repeatedly applying `g` until predicate `p` returns `true`.

  @param {'b => bool} p - The termination predicate.
  @param {'b => ('a, 'b)} g - The step function returning the next element and next seed.
  @param {'b} b - The initial seed value.
  @return {list<'a>} - The generated list.
*/
let unfold: ('b => bool, 'b => ('a, 'b), 'b) => list<'a>
