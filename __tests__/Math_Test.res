open Jest
open Expect

module Math = StdlibFp.Math

describe("Math.gcd", () => {
  test("computes gcd of positive integers", () => {
    expect((Math.gcd(48, 18), Math.gcd(18, 48), Math.gcd(54, 24)))->toEqual((6, 6, 6))
  })

  test("returns 1 for coprime integers", () => {
    expect((Math.gcd(17, 13), Math.gcd(35, 64), Math.gcd(1, 99)))->toEqual((1, 1, 1))
  })

  test("handles equal integers and multiples", () => {
    expect((Math.gcd(12, 12), Math.gcd(6, 18), Math.gcd(18, 6)))->toEqual((12, 6, 6))
  })

  test("handles zero arguments", () => {
    expect((Math.gcd(0, 7), Math.gcd(7, 0), Math.gcd(0, 0)))->toEqual((7, 7, 0))
  })

  test("handles negative arguments", () => {
    expect((
      Math.gcd(-6, 9),
      Math.gcd(6, -9),
      Math.gcd(-6, -9),
      Math.gcd(0, -5),
      Math.gcd(-5, 0),
    ))->toEqual((3, 3, 3, 5, 5))
  })

  test("handles Int.Constants.minValue without overflow", () => {
    expect((
      Math.gcd(Int.Constants.minValue, 6),
      Math.gcd(6, Int.Constants.minValue),
      Math.gcd(Int.Constants.minValue, -1),
      Math.gcd(Int.Constants.minValue, 1073741824),
    ))->toEqual((2, 2, 1, 1073741824))
  })

  test("throws on 32-bit overflow for gcd(minValue, 0)", () => {
    expect(() => Math.gcd(Int.Constants.minValue, 0))->toThrow
  })

  test("throws on 32-bit overflow for gcd(0, minValue)", () => {
    expect(() => Math.gcd(0, Int.Constants.minValue))->toThrow
  })

  test("throws on 32-bit overflow for gcd(minValue, minValue)", () => {
    expect(() => Math.gcd(Int.Constants.minValue, Int.Constants.minValue))->toThrow
  })
})

describe("Math.lcm", () => {
  test("computes lcm of positive integers", () => {
    expect((Math.lcm(4, 6), Math.lcm(6, 4), Math.lcm(12, 18)))->toEqual((12, 12, 36))
  })

  test("computes lcm of coprime integers", () => {
    expect((Math.lcm(7, 5), Math.lcm(9, 10)))->toEqual((35, 90))
  })

  test("handles equal integers and multiples", () => {
    expect((Math.lcm(12, 12), Math.lcm(6, 18), Math.lcm(18, 6)))->toEqual((12, 18, 18))
  })

  test("returns 0 when either argument is zero", () => {
    expect((
      Math.lcm(0, 5),
      Math.lcm(5, 0),
      Math.lcm(0, 0),
      Math.lcm(0, -5),
      Math.lcm(-5, 0),
    ))->toEqual((0, 0, 0, 0, 0))
  })

  test("returns non-negative result for negative arguments", () => {
    expect((Math.lcm(-6, 9), Math.lcm(6, -9), Math.lcm(-6, -9)))->toEqual((18, 18, 18))
  })

  test("avoids unnecessary 32-bit overflow by dividing before multiplying", () => {
    expect((
      Math.lcm(100000, 100000),
      Math.lcm(100000, 150000),
      Math.lcm(-100000, 100000),
    ))->toEqual((100000, 300000, 100000))
  })

  test("handles large non-overflowing values near Int.Constants.maxValue", () => {
    expect((
      Math.lcm(46340, 46341),
      Math.lcm(Int.Constants.maxValue, 1),
      Math.lcm(Int.Constants.maxValue, Int.Constants.maxValue),
      Math.lcm(Int.Constants.minValue, 0),
      Math.lcm(0, Int.Constants.minValue),
    ))->toEqual((2147441940, Int.Constants.maxValue, Int.Constants.maxValue, 0, 0))
  })

  test("throws on 32-bit overflow for lcm(50000, 50001)", () => {
    expect(() => Math.lcm(50000, 50001))->toThrow
  })

  test("throws on 32-bit overflow for lcm(minValue, 1)", () => {
    expect(() => Math.lcm(Int.Constants.minValue, 1))->toThrow
  })

  test("throws on 32-bit overflow for lcm(minValue, 2)", () => {
    expect(() => Math.lcm(Int.Constants.minValue, 2))->toThrow
  })
})

describe("Math.BigInt.gcd", () => {
  test("computes gcd of positive bigints", () => {
    expect((
      Math.BigInt.gcd(48n, 18n),
      Math.BigInt.gcd(18n, 48n),
      Math.BigInt.gcd(54n, 24n),
    ))->toEqual((6n, 6n, 6n))
  })

  test("returns 1n for coprime bigints", () => {
    expect((Math.BigInt.gcd(17n, 13n), Math.BigInt.gcd(35n, 64n)))->toEqual((1n, 1n))
  })

  test("handles equal bigints, multiples, and zero", () => {
    expect((
      Math.BigInt.gcd(12n, 12n),
      Math.BigInt.gcd(6n, 18n),
      Math.BigInt.gcd(18n, 6n),
      Math.BigInt.gcd(0n, 7n),
      Math.BigInt.gcd(7n, 0n),
      Math.BigInt.gcd(0n, 0n),
    ))->toEqual((12n, 6n, 6n, 7n, 7n, 0n))
  })

  test("handles large bigints beyond 2^53", () => {
    expect((
      Math.BigInt.gcd(12000000000000000000n, 18000000000000000000n),
      Math.BigInt.gcd(1000000000000000000n, 1000000000000000001n),
    ))->toEqual((6000000000000000000n, 1n))
  })

  test("handles negative bigints", () => {
    expect((
      Math.BigInt.gcd(-6n, 9n),
      Math.BigInt.gcd(6n, -9n),
      Math.BigInt.gcd(-6n, -9n),
      Math.BigInt.gcd(0n, -5n),
      Math.BigInt.gcd(-5n, 0n),
    ))->toEqual((3n, 3n, 3n, 5n, 5n))
  })
})

describe("Math.BigInt.lcm", () => {
  test("computes lcm of positive, coprime, equal, and multiple bigints", () => {
    expect((
      Math.BigInt.lcm(4n, 6n),
      Math.BigInt.lcm(7n, 5n),
      Math.BigInt.lcm(12n, 12n),
      Math.BigInt.lcm(6n, 18n),
      Math.BigInt.lcm(18n, 6n),
    ))->toEqual((12n, 35n, 12n, 18n, 18n))
  })

  test("returns 0n when either argument is zero", () => {
    expect((
      Math.BigInt.lcm(0n, 5n),
      Math.BigInt.lcm(5n, 0n),
      Math.BigInt.lcm(0n, 0n),
      Math.BigInt.lcm(0n, -5n),
      Math.BigInt.lcm(-5n, 0n),
    ))->toEqual((0n, 0n, 0n, 0n, 0n))
  })

  test("returns non-negative result for negative bigints", () => {
    expect((
      Math.BigInt.lcm(-6n, 9n),
      Math.BigInt.lcm(6n, -9n),
      Math.BigInt.lcm(-6n, -9n),
    ))->toEqual((18n, 18n, 18n))
  })

  test("handles large bigints beyond 2^53", () => {
    expect((
      Math.BigInt.lcm(12000000000000000000n, 18000000000000000000n),
      Math.BigInt.lcm(1000000000000000000n, 1000000000000000001n),
    ))->toEqual((36000000000000000000n, 1000000000000000001000000000000000000n))
  })
})

describe("Math.BigInt.max", () => {
  test("returns larger of positive, negative, zero, and equal bigints", () => {
    expect((
      Math.BigInt.max(10n, 20n),
      Math.BigInt.max(20n, 10n),
      Math.BigInt.max(5n, 5n),
      Math.BigInt.max(-10n, -20n),
      Math.BigInt.max(-20n, -10n),
      Math.BigInt.max(-5n, 0n),
      Math.BigInt.max(0n, 5n),
      Math.BigInt.max(-5n, 5n),
      Math.BigInt.max(0n, 0n),
    ))->toEqual((20n, 20n, 5n, -10n, -10n, 0n, 5n, 5n, 0n))
  })

  test("handles large bigints beyond 2^53", () => {
    expect((
      Math.BigInt.max(9007199254740993n, 9007199254740994n),
      Math.BigInt.max(-9007199254740993n, -9007199254740994n),
    ))->toEqual((9007199254740994n, -9007199254740993n))
  })
})

describe("Math.BigInt.min", () => {
  test("returns smaller of positive, negative, zero, and equal bigints", () => {
    expect((
      Math.BigInt.min(10n, 20n),
      Math.BigInt.min(20n, 10n),
      Math.BigInt.min(5n, 5n),
      Math.BigInt.min(-10n, -20n),
      Math.BigInt.min(-20n, -10n),
      Math.BigInt.min(-5n, 0n),
      Math.BigInt.min(0n, 5n),
      Math.BigInt.min(-5n, 5n),
      Math.BigInt.min(0n, 0n),
    ))->toEqual((10n, 10n, 5n, -20n, -20n, -5n, 0n, -5n, 0n))
  })

  test("handles large bigints beyond 2^53", () => {
    expect((
      Math.BigInt.min(9007199254740993n, 9007199254740994n),
      Math.BigInt.min(-9007199254740993n, -9007199254740994n),
    ))->toEqual((9007199254740993n, -9007199254740994n))
  })
})
