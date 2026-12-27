open StdlibFp

open Jest
open Expect

describe("unwrapUnsafe", () => {
  test("returns the wrapped value for a Some", () =>
    expect(Option.unwrapUnsafe(Some(1)))->toEqual(1)
  )
  test("raises for a None", () => toThrow(expect(() => ignore(Option.unwrapUnsafe(None)))))
})
describe("and_", () => {
  test("returns second argument", () => expect(Option.and_(Some(1), Some(15)))->toEqual(Some(15)))

  test("returns none", () => expect(Option.and_(None, Some(15)))->toEqual(None))

  test("returns none", () => expect(Option.and_(Some(1), None))->toEqual(None))

  test("returns none", () => expect(Option.and_(None, None))->toEqual(None))
})

describe("or_", () => {
  test("returns first argument", () => expect(Option.or_(Some(1), Some(15)))->toEqual(Some(1)))

  test("returns second argument some", () => expect(Option.or_(None, Some(15)))->toEqual(Some(15)))

  test("returns first argument some", () => expect(Option.or_(Some(1), None))->toEqual(Some(1)))

  test("returns none", () => expect(Option.or_(None, None))->toEqual(None))
})

describe("orElse", () => {
  test("returns first Some when both are Some", () =>
    expect(Option.orElse(Some(1), Some(15)))->toEqual(Some(1))
  )

  test("returns first Some when second is None", () =>
    expect(Option.orElse(Some(1), None))->toEqual(Some(1))
  )

  test("returns second Some when first is None", () =>
    expect(Option.orElse(None, Some(15)))->toEqual(Some(15))
  )

  test("returns None when both are None", () =>
    expect(Option.orElse(None, None))->toEqual(None)
  )
})

describe("both", () => {
  test("returns both as pair", () =>
    expect(Option.both(Some(3004), Some("Ant")))->toEqual(Some(3004, "Ant"))
  )

  test("returns none", () => expect(Option.both(None, Some("Ant")))->toEqual(None))

  test("returns none", () => expect(Option.both(Some(3004), None))->toEqual(None))

  test("returns none", () => expect(Option.both(None, None))->toEqual(None))
})

describe("flatten", () => {
  test("returns option layers as single option layer", () =>
    expect(Option.flatten(Some(Some(4))))->toEqual(Some(4))
  )

  test("returns none", () => expect(Option.flatten(Some(None)))->toEqual(None))

  test("returns none", () => expect(Option.flatten(None))->toEqual(None))
})

describe("map", () => {
  test("returns transformed value from inside option arg", () =>
    expect(Some(9)->Option.map(x => x * x))->toEqual(Some(81))
  )

  test("returns transformed value from inside option arg", () =>
    expect(Some(9)->Option.map(Int.toString(_)))->toEqual(Some("9"))
  )

  test("returns none", () => expect(None->Option.map(x => x * x))->toEqual(None))
})

describe("map2", () => {
  test("returns transformed value from two option arg", () =>
    expect(Option.map2(Some(3), Some(4), Int.add))->toEqual(Some(7))
  )

  test("returns none", () => expect(Option.map2(Some(3), None, Int.add))->toEqual(None))
  test("returns none", () => expect(Option.map2(None, Some(4), Int.add))->toEqual(None))
})

describe("andThen", () => {
  test("returns result of callback", () =>
    expect(Option.andThen(Some(list{1, 2, 3}), List.head))->toEqual(Some(1))
  )

  test("returns none", () => expect(Option.andThen(Some(list{}), List.head))->toEqual(None))
})

describe("unwrap", () => {
  test("returns unwrapped [option('a)]", () => expect(Option.unwrap(Some(42), 99))->toEqual(42))

  test("returns default", () => expect(Option.unwrap(None, 99))->toEqual(99))
})

describe("isSome", () => {
  test("returns true if is a Some", () => expect(Option.isSome(Some(3004)))->toEqual(true))

  test("returns false if is a None", () => expect(Option.isSome(None))->toEqual(false))
})

describe("isNone", () => {
  test("returns false if is a Some", () => expect(Option.isNone(Some(3004)))->toEqual(false))

  test("returns true if is a None", () => expect(Option.isNone(None))->toEqual(true))
})

describe("toArray", () => {
  test("returns option as array", () => expect(Option.toArray(Some(3004)))->toEqual([3004]))

  test("returns empty array if None", () => expect(Option.toArray(None))->toEqual([]))
})

describe("toList", () => {
  test("returns option as list", () => expect(Option.toList(Some(3004)))->toEqual(list{3004}))

  test("returns empty list if None", () => expect(Option.toList(None))->toEqual(list{}))
})

describe("equal", () => {
  test("returns bool true if options are equal", () =>
    expect(Option.equal(Some(1), Some(1), Int.equal))->toEqual(true)
  )

  test("returns bool true if options are equal", () =>
    expect(Option.equal(Some(1), Some(3), Int.equal))->toEqual(false)
  )

  test("returns bool true if options are equal", () =>
    expect(Option.equal(Some(1), None, Int.equal))->toEqual(false)
  )
  test("returns bool true if options are equal", () =>
    expect(Option.equal(None, None, Int.equal))->toEqual(true)
  )
})

describe("compare", () => {
  test("returns comparative value -1, 0, or 1", () =>
    expect(Option.compare(Some(1), Some(3), Int.compare))->toEqual(Ordering.less)
  )

  test("returns comparative value -1, 0, or 1", () =>
    expect(Option.compare(Some(1), None, Int.compare))->toEqual(Ordering.greater)
  )

  test("returns comparative value -1, 0, or 1", () =>
    expect(Option.compare(None, None, Int.compare))->toEqual(Ordering.equal)
  )
})

describe("fromMaybe", () => {
  test("returns unwrapped value for Some and default for None", () =>
    expect((Option.fromMaybe(Some(42), 0), Option.fromMaybe(None, 0)))->toEqual((42, 0))
  )
})

describe("arrayToMaybe", () => {
  test("returns None for empty array and Some first element for non-empty array", () =>
    expect((Option.arrayToMaybe([]), Option.arrayToMaybe([10, 20])))->toEqual((None, Some(10)))
  )
})

describe("listToMaybe", () => {
  test("returns None for empty list and Some head for non-empty list", () =>
    expect((Option.listToMaybe(list{}), Option.listToMaybe(list{10, 20})))->toEqual((
      None,
      Some(10),
    ))
  )
})

describe("all", () => {
  test("returns Some empty array for empty input", () =>
    expect(Option.all([]))->toEqual(Some([]))
  )

  test("returns Some array when all elements are Some", () =>
    expect(Option.all([Some(1), Some(2), Some(3)]))->toEqual(Some([1, 2, 3]))
  )

  test("returns None when any element is None", () =>
    expect(Option.all([Some(1), None, Some(3)]))->toEqual(None)
  )

  test("handles single element arrays", () =>
    expect((Option.all([Some(42)]), Option.all([None])))->toEqual((Some([42]), None))
  )
})

describe("tap", () => {
  test("runs side effect for Some", () => {
    let seen = []
    let result = Option.tap(Some(42), v => seen->Array.push(v))
    expect((result, seen))->toEqual(((), [42]))
  })

  test("skips side effect for None", () => {
    let seen = []
    let result = Option.tap(None, v => seen->Array.push(v))
    expect((result, seen))->toEqual(((), []))
  })
})
