/**
  `compare(a, b)` compares two bigints and returns an `Ordering.t`.

  @param {bigint} a - The first bigint to compare.
  @param {bigint} b - The second bigint to compare.
  @return {Ordering.t} - The ordering relationship between `a` and `b`.
*/
external compare: (bigint, bigint) => Ordering.t = "%compare"
