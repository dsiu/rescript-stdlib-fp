open Jest
open Expect

module BigInt = StdlibFp.BigInt
module Ordering = StdlibFp.Ordering

describe("BigInt.compare", () => {
  test("returns Ordering.less when first argument is smaller", () => {
    expect((BigInt.compare(1n, 2n), BigInt.compare(0n, 1n)))->toEqual((
      Ordering.less,
      Ordering.less,
    ))
  })

  test("returns Ordering.equal when arguments are equal", () => {
    expect((
      BigInt.compare(0n, 0n),
      BigInt.compare(42n, 42n),
      BigInt.compare(-42n, -42n),
    ))->toEqual((Ordering.equal, Ordering.equal, Ordering.equal))
  })

  test("returns Ordering.greater when first argument is larger", () => {
    expect((BigInt.compare(2n, 1n), BigInt.compare(1n, 0n)))->toEqual((
      Ordering.greater,
      Ordering.greater,
    ))
  })

  test("handles negative numbers and zero", () => {
    expect((
      BigInt.compare(-10n, -5n),
      BigInt.compare(-5n, -10n),
      BigInt.compare(-1n, 0n),
      BigInt.compare(0n, -1n),
      BigInt.compare(-1n, 1n),
      BigInt.compare(1n, -1n),
    ))->toEqual((
      Ordering.less,
      Ordering.greater,
      Ordering.less,
      Ordering.greater,
      Ordering.less,
      Ordering.greater,
    ))
  })

  test("handles large bigints beyond 2^53", () => {
    let a = 9007199254740993n
    let b = 9007199254740994n
    let huge = 123456789012345678901234567890n
    let hugePlusOne = 123456789012345678901234567891n
    let negHuge = -123456789012345678901234567890n
    let negHugeMinusOne = -123456789012345678901234567891n
    expect((
      BigInt.compare(a, b),
      BigInt.compare(b, a),
      BigInt.compare(a, a),
      BigInt.compare(huge, hugePlusOne),
      BigInt.compare(hugePlusOne, huge),
      BigInt.compare(huge, huge),
      BigInt.compare(negHugeMinusOne, negHuge),
      BigInt.compare(negHuge, negHugeMinusOne),
    ))->toEqual((
      Ordering.less,
      Ordering.greater,
      Ordering.equal,
      Ordering.less,
      Ordering.greater,
      Ordering.equal,
      Ordering.less,
      Ordering.greater,
    ))
  })
})
