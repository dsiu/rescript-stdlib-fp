include module type of Math

/**
  `gcd(a, b)` returns the greatest common divisor of two 32-bit signed integers as a non-negative `int`.
  Throws a JS `Error` if the result overflows 32-bit signed `int` (when the exact GCD is `2147483648`).

  @param {int} a - The first integer.
  @param {int} b - The second integer.
  @return {int} - The non-negative greatest common divisor of `a` and `b`.
*/
let gcd: (int, int) => int

/**
  `lcm(a, b)` returns the least common multiple of two 32-bit signed integers as a non-negative `int`.
  Returns `0` if either argument is `0`.
  Throws a JS `Error` if the result exceeds `Int.Constants.maxValue`.

  @param {int} a - The first integer.
  @param {int} b - The second integer.
  @return {int} - The non-negative least common multiple of `a` and `b`.
*/
let lcm: (int, int) => int

module BigInt: {
  /**
    `gcd(a, b)` returns the greatest common divisor of two bigints as a non-negative `bigint`.

    @param {bigint} a - The first bigint.
    @param {bigint} b - The second bigint.
    @return {bigint} - The non-negative greatest common divisor of `a` and `b`.
  */
  let gcd: (bigint, bigint) => bigint

  /**
    `lcm(a, b)` returns the least common multiple of two bigints as a non-negative `bigint`.
    Returns `0n` if either argument is `0n`.

    @param {bigint} a - The first bigint.
    @param {bigint} b - The second bigint.
    @return {bigint} - The non-negative least common multiple of `a` and `b`.
  */
  let lcm: (bigint, bigint) => bigint

  /**
    `max(a, b)` returns the greater of two bigints.

    @param {bigint} a - The first bigint.
    @param {bigint} b - The second bigint.
    @return {bigint} - The larger of `a` and `b`.
  */
  let max: (bigint, bigint) => bigint

  /**
    `min(a, b)` returns the smaller of two bigints.

    @param {bigint} a - The first bigint.
    @param {bigint} b - The second bigint.
    @return {bigint} - The smaller of `a` and `b`.
  */
  let min: (bigint, bigint) => bigint
}
