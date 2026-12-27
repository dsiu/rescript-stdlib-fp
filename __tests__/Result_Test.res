open StdlibFp

open Jest
open Expect

open Result
describe("ok", () => {
  test("returns ok type", () =>
    expect(Result.ok(String.reverse("desserts")))->toEqual(Ok("stressed"))
  )
  test("returns ok type", () =>
    expect(List.map(list{1, 2, 3}, Result.ok))->toEqual(list{Ok(1), Ok(2), Ok(3)})
  )
})

describe("error", () => {
  test("returns error type", () => expect(Result.error(Int.negate(3)))->toEqual(Error(-3)))
  test("returns error type", () =>
    expect(List.map(list{1, 2, 3}, Result.error))->toEqual(list{Error(1), Error(2), Error(3)})
  )
})

describe("fromOption", () => {
  test("maps None into Error", () =>
    expect(fromOption(~error="error message", None))->toEqual(Error("error message"))
  )
  test("maps Some into Ok", () =>
    expect(fromOption(~error="error message", Some(10)))->toEqual(Ok(10))
  )
})

describe("isOk", () => {
  test("returns true if result is Ok", () => expect(Result.isOk(Ok(3)))->toEqual(true))
  test("returns false if result is Error", () => expect(Result.isOk(Error(3)))->toEqual(false))
})

describe("isError", () => {
  test("returns false if result is Ok", () => expect(Result.isError(Ok(3)))->toEqual(false))
  test("returns true if result is Error", () => expect(Result.isError(Error(3)))->toEqual(true))
})

describe("and_", () => {
  test("returns second arg if both are Ok", () =>
    expect(Result.and_(Ok("Antelope"), Ok("Salmon")))->toEqual(Ok("Salmon"))
  )
  test("returns first error arg", () =>
    expect(Result.and_(Error("Finch"), Ok("Salmon")))->toEqual(Error("Finch"))
  )

  test("returns first error arg", () =>
    expect(Result.and_(Ok("Antelope"), Error("Finch")))->toEqual(Error("Finch"))
  )

  test("returns first error arg", () =>
    expect(Result.and_(Error("Honey bee"), Error("Finch")))->toEqual(Error("Honey bee"))
  )
})

describe("or_", () => {
  test("returns first arg if both are Ok", () =>
    expect(Result.or_(Ok("Boar"), Ok("Gecko")))->toEqual(Ok("Boar"))
  )
  test("returns ok arg", () =>
    expect(Result.or_(Error("Periwinkle"), Ok("Gecko")))->toEqual(Ok("Gecko"))
  )

  test("returns ok arg", () =>
    expect(Result.or_(Ok("Boar"), Error("Periwinkle")))->toEqual(Ok("Boar"))
  )

  test("returns second arg", () =>
    expect(Result.or_(Error("Periwinkle"), Error("Robin")))->toEqual(Error("Robin"))
  )
})

describe("orElse", () => {
  test("returns Ok when one argument is Ok and the other is Error", () =>
    expect((
      Result.orElse(Ok("Boar"), Error("Periwinkle")),
      Result.orElse(Error("Periwinkle"), Ok("Gecko")),
    ))->toEqual((Ok("Boar"), Ok("Gecko")))
  )
})

describe("attempt", () => {
  exception TestFailure
  test("wraps returned value in Ok", () => expect(Result.attempt(() => 1 + 2))->toEqual(Ok(3)))
  test("catches raised exception as Error", () =>
    expect(
      switch Result.attempt(() => raise(TestFailure)) {
      | Error(TestFailure) => true
      | _ => false
      },
    )->toEqual(true)
  )
})

describe("both", () => {
  test("combines two Ok values into a tuple", () =>
    expect(Result.both(Ok("Badger"), Ok("Rhino")))->toEqual(Ok(("Badger", "Rhino")))
  )
  test("returns the first Error", () =>
    expect((
      Result.both(Error("first"), Ok("Rhino")),
      Result.both(Ok("Badger"), Error("second")),
      Result.both(Error("first"), Error("second")),
    ))->toEqual((Error("first"), Error("second"), Error("first")))
  )
})

describe("flatten", () => {
  test("collapses nested Result values", () =>
    expect((
      Result.flatten(Ok(Ok(2))),
      Result.flatten(Ok(Error("inner"))),
      Result.flatten(Error("outer")),
    ))->toEqual((Ok(2), Error("inner"), Error("outer")))
  )
})

describe("unwrap", () => {
  test("returns Ok value or fallback default", () =>
    expect((Result.unwrap(Ok(12), 0), Result.unwrap(Error("bad"), 0)))->toEqual((12, 0))
  )
})

describe("unwrapLazy", () => {
  test("returns Ok value without forcing default", () => {
    let forced = ref(false)
    let default = Lazy.from_fun(() => {
      forced := true
      "Gecko"
    })
    let result = Result.unwrapLazy(Ok("Boar"), ~default)
    expect((result, forced.contents))->toEqual(("Boar", false))
  })
  test("returns forced default arg if error", () =>
    expect(Result.unwrapLazy(Error("Periwinkle"), ~default=Lazy.from_val("Gecko")))->toEqual(
      "Gecko",
    )
  )
})

describe("unwrapUnsafe", () => {
  test("returns wrapped value for Ok", () => expect(Result.unwrapUnsafe(Ok(12)))->toEqual(12))
  test("throws for Error", () => toThrow(expect(() => ignore(Result.unwrapUnsafe(Error("bad"))))))
})

describe("unwrapError", () => {
  test("returns Error value or default for Ok", () =>
    expect((
      Result.unwrapError(Error("Swallow"), ~default="Ladybird"),
      Result.unwrapError(Ok(5), ~default="Ladybird"),
    ))->toEqual(("Swallow", "Ladybird"))
  )
})

describe("map2", () => {
  test("combines two Ok values with f", () =>
    expect(Result.map2(Ok(7), Ok(3), Int.add))->toEqual(Ok(10))
  )
  test("returns the first Error", () =>
    expect((
      Result.map2(Error("A"), Ok(3), Int.add),
      Result.map2(Ok(7), Error("B"), Int.add),
      Result.map2(Error("A"), Error("B"), Int.add),
    ))->toEqual((Error("A"), Error("B"), Error("A")))
  )
})

describe("values", () => {
  test("unwraps all Ok values or returns the first Error", () =>
    expect((
      Result.values(list{}),
      Result.values(list{Ok(1), Ok(2), Ok(3)}),
      Result.values(list{Ok(1), Error("two"), Ok(3), Error("four")}),
    ))->toEqual((Ok(list{}), Ok(list{1, 2, 3}), Error("two")))
  )
})

describe("combine", () => {
  test("combines a list of Ok values or returns the first Error", () =>
    expect((
      Result.combine(list{}),
      Result.combine(list{Ok(1), Ok(2), Ok(3)}),
      Result.combine(list{Ok(1), Error("two"), Ok(3), Error("four")}),
    ))->toEqual((Ok(list{}), Ok(list{1, 2, 3}), Error("two")))
  )
})

describe("map", () => {
  test("transforms Ok and leaves Error untouched", () =>
    expect((
      Result.map(Ok(3), x => x + 1),
      Result.map(Error("three"), x => x + 1),
    ))->toEqual((Ok(4), Error("three")))
  )
})

describe("mapError", () => {
  test("transforms Error and leaves Ok untouched", () =>
    expect((
      Result.mapError(Ok(3), String.reverse),
      Result.mapError(Error("bad"), String.reverse),
    ))->toEqual((Ok(3), Error("dab")))
  )
})

describe("andThen", () => {
  test("chains fallible computations and short-circuits on Error", () => {
    let doublePositive = x => x > 0 ? Ok(x * 2) : Error("non-positive")
    expect((
      Result.andThen(Ok(4), doublePositive),
      Result.andThen(Ok(-1), doublePositive),
      Result.andThen(Error("initial"), doublePositive),
    ))->toEqual((Ok(8), Error("non-positive"), Error("initial")))
  })
})

describe("tap", () => {
  test("runs side effect only for Ok", () => {
    let seen = ref([])
    Result.tap(Ok("Dog"), v => Array.push(seen.contents, v))
    Result.tap(Error("nope"), v => Array.push(seen.contents, v))
    expect(seen.contents)->toEqual(["Dog"])
  })
})

describe("toOption", () => {
  test("converts Ok to Some and Error to None", () =>
    expect((Result.toOption(Ok(42)), Result.toOption(Error("missing"))))->toEqual((Some(42), None))
  )
})

describe("all", () => {
  test("returns Ok empty array for empty input", () =>
    expect(Result.all([]))->toEqual(Ok([]))
  )

  test("returns Ok array when all elements are Ok", () =>
    expect(Result.all([Ok(1), Ok(2), Ok(3)]))->toEqual(Ok([1, 2, 3]))
  )

  test("returns Error when a single element is Error", () =>
    expect(Result.all([Ok(1), Error("bad"), Ok(3)]))->toEqual(Error("bad"))
  )

  test("returns the first Error when multiple elements are Error", () =>
    expect(Result.all([Ok(1), Error("first"), Error("second")]))->toEqual(Error("first"))
  )
})
