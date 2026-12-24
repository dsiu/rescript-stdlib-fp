open StdlibFp

open Jest
open Expect

test("identity", () => expect(Fun.identity(1))->toEqual(1))
test("ignore", () => expect(Fun.ignore(1))->toEqual())
test("constant", () => expect(Fun.constant(1, 2))->toEqual(1))
test("sequence", () => expect(Fun.sequence(1, 2))->toEqual(2))
test("flip", () => expect(Fun.flip(Int.subtract)(2, 4))->toEqual(2))
test("negate", () => {
  let num = 5
  let greaterThanFour = n => n > 4
  expect(Fun.negate(greaterThanFour, num))->toEqual(false)
})
test("apply", () => expect(Fun.apply(a => a + 1, 1))->toEqual(2))
let increment = x => x + 1
let double = x => x * 2
test("compose applies right-to-left", () => expect(Fun.compose(increment, double)(1))->toEqual(3))
test("compose heterogeneous types", () =>
  expect(Function.compose(n => Int.toString(n), String.length)("hello"))->toEqual("5")
)
test("compose passes directly to Array.map without placeholder", () =>
  expect(["a", "bb", "ccc"]->Array.map(Function.compose(Int.isEven, String.length)))->toEqual([
    false,
    true,
    false,
  ])
)
test("andThen applies left-to-right", () => expect(Fun.andThen(increment, double)(1))->toEqual(4))
test("andThen passes directly to Array.map without placeholder", () =>
  expect([1, 2, 3]->Array.map(increment->Fun.andThen(double)))->toEqual([4, 6, 8])
)
test("tap", () =>
  expect(
    Fun.tap(
      ~f=Array.reverse,
      Fun.tap(~f=numbers => ignore(numbers[1] = 0), Array.filter([1, 3, 2, 5, 4], Int.isEven)),
    ),
  )->toEqual([0, 2])
)

test("curry", () => expect(Fun.curry(((a, b)) => a / b, 8, 4))->toEqual(2))
test("uncurry", () => expect(Fun.uncurry((a, b) => a / b, (8, 4)))->toEqual(2))
test("curry3", () => {
  let tupleAdder = ((a, b, c)) => a + b + c
  expect(Fun.curry3(tupleAdder, 3, 4, 5))->toEqual(12)
})
test("uncurry3", () => {
  let curriedAdder = (a, b, c) => a + b + c
  expect(Fun.uncurry3(curriedAdder, (3, 4, 5)))->toEqual(12)
})

test("id", () => expect((Fun.id(42), Fun.id("abc")))->toEqual((42, "abc")))
test("coerce", () => expect((Fun.coerce(42), Fun.coerce("abc")))->toEqual((42, "abc")))
test("eq", () => {
  let arr = [1, 2]
  expect((Fun.eq(1, 1), Fun.eq(1, 2), Fun.eq(arr, arr), Fun.eq([1, 2], [1, 2])))->toEqual((
    true,
    false,
    true,
    false,
  ))
})
test("const", () => expect(Fun.const("keep")(999))->toEqual("keep"))
test("complement", () =>
  expect((Fun.complement(Int.isEven)(4), Fun.complement(Int.isEven)(5)))->toEqual((false, true))
)
test("on", () => expect(Fun.on(\"+", String.length)("ab", "cde"))->toEqual(5))
test("on passes directly to Array.toSorted without placeholder", () =>
  expect([(2, "b"), (1, "a"), (3, "c")]->Array.toSorted(Fun.on(Int.compare, Tuple2.first)))->toEqual([
    (1, "a"),
    (2, "b"),
    (3, "c"),
  ])
)
test("applyWhen", () =>
  expect((Fun.applyWhen(true, increment)(10), Fun.applyWhen(false, increment)(10)))->toEqual((
    11,
    10,
  ))
)
test("andThen3", () => expect(Fun.andThen3(increment, double, Int.toString(_))(3))->toEqual("8"))
test("andThen4", () =>
  expect(Fun.andThen4(increment, double, Int.toString(_), String.length)(49))->toEqual(3)
)
test("flow aliases", () =>
  expect((
    [1, 2, 3]->Array.map(increment->Fun.flow(double)),
    Fun.flow3(increment, double, Int.toString(_))(3),
    Fun.flow4(increment, double, Int.toString(_), String.length)(49),
  ))->toEqual(([4, 6, 8], "8", 3))
)
test("pipe aliases", () =>
  expect((
    [1, 2, 3]->Array.map(increment->Fun.pipe(double)),
    Fun.pipe3(increment, double, Int.toString(_))(3),
    Fun.pipe4(increment, double, Int.toString(_), String.length)(49),
  ))->toEqual(([4, 6, 8], "8", 3))
)
