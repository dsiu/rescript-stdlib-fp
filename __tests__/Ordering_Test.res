open Jest
open Expect

module Ordering = StdlibFp.Ordering
module BigInt = StdlibFp.BigInt

describe("Ordering.toInt", () => {
  test("converts Ordering.less, Ordering.equal, and Ordering.greater", () => {
    expect((
      Ordering.less->Ordering.toInt,
      Ordering.equal->Ordering.toInt,
      Ordering.greater->Ordering.toInt,
    ))->toEqual((-1, 0, 1))
  })

  test("converts results from Int.compare", () => {
    expect((
      Int.compare(1, 2)->Ordering.toInt,
      Int.compare(2, 2)->Ordering.toInt,
      Int.compare(3, 2)->Ordering.toInt,
    ))->toEqual((-1, 0, 1))
  })

  test("converts results from String.compare", () => {
    expect((
      String.compare("apple", "banana")->Ordering.toInt,
      String.compare("apple", "apple")->Ordering.toInt,
      String.compare("banana", "apple")->Ordering.toInt,
    ))->toEqual((-1, 0, 1))
  })

  test("converts results from BigInt.compare", () => {
    expect((
      BigInt.compare(-10n, 10n)->Ordering.toInt,
      BigInt.compare(9007199254740993n, 9007199254740993n)->Ordering.toInt,
      BigInt.compare(9007199254740994n, 9007199254740993n)->Ordering.toInt,
    ))->toEqual((-1, 0, 1))
  })
})
