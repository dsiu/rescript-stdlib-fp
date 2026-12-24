open StdlibFp
open Jest
open Expect

@@warning("-27")

open! Array
describe("singleton", () => {
  test("equals an array literal of the same value", () => expect(singleton(1234))->toEqual([1234]))
  test("has length one", () => expect(length(singleton(1)))->toEqual(1))
})
describe("length", () => {
  test("equals an array literal of the same value", () => expect(length([]))->toEqual(0))
  test("has length one", () => expect(length(['a']))->toEqual(1))
  test("has length two", () => expect(length(["a", "b"]))->toEqual(2))
})
describe("isEmpty", () => {
  test("returns true for empty array literals", () => expect(isEmpty([]))->toEqual(true))
  test("returns false for literals a non-zero number of elements", () =>
    expect(isEmpty([1234]))->toEqual(false)
  )
})
describe("initialize", () => {
  test("create empty array", () => expect(initialize(0, Fun.identity))->toEqual([]))
  test("negative length gives an empty array", () =>
    expect(initialize(-1, Fun.identity))->toEqual([])
  )
  test("create array initialize", () => expect(initialize(3, Fun.identity))->toEqual([0, 1, 2]))
})
describe("repeat", () => {
  test("length zero creates an empty array", () => expect(repeat(0, ~length=0))->toEqual([]))
  test("negative length gives an empty array", () => expect(repeat(~length=-1, 0))->toEqual([]))
  test("create array of ints", () => expect(repeat(0, ~length=3))->toEqual([0, 0, 0]))
  test("create array strings", () =>
    expect(repeat("cat", ~length=3))->toEqual(["cat", "cat", "cat"])
  )
})
describe("range", () => {
  test("returns an array of the integers from zero and upto but not including [to]", () =>
    expect(range(5))->toEqual([0, 1, 2, 3, 4])
  )
  test("returns an empty array [to] is zero", () => expect(range(0))->toEqual([]))
  test("takes an optional [from] argument to start create empty array", () =>
    expect(range(~from=2, 5))->toEqual([2, 3, 4])
  )
  test("can start from negative values", () =>
    expect(range(~from=-2, 3))->toEqual([-2, -1, 0, 1, 2])
  )
  test("returns an empty array [from] > [to_]", () => expect(range(~from=5, 0))->toEqual([]))
})
describe("fromList", () =>
  test("transforms a list into an array of the same elements", () =>
    expect(List.toArray(list{1, 2, 3}))->toEqual([1, 2, 3])
  )
)
describe("toList", () =>
  test("transform an array into a list of the same elements", () =>
    expect(List.fromArray([1, 2, 3]))->toEqual(list{1, 2, 3})
  )
)
describe("toIndexedList", () => {
  test("returns an empty list for an empty array", () => expect(toIndexedList([]))->toEqual(list{}))
  test("transforms an array into a list of tuples", () =>
    expect(toIndexedList(["cat", "dog"]))->toEqual(list{(0, "cat"), (1, "dog")})
  )
})

describe("clone", () => {
  test("returns a shallow copy of an int array", () => {
    let numbers = [1, 2, 3]
    let otherNumbers = clone(numbers)
    numbers[1] = 9
    expect((numbers, otherNumbers))->toEqual(([1, 9, 3], [1, 2, 3]))
  })
  test("creates a shallow copy that shares nested arrays", () => {
    let numberGrid = [[1, 2, 3], [4, 5, 6], [7, 8, 9]]
    let numberGridCopy = clone(numberGrid)
    numberGrid->Array.getUnsafe(1)->Array.setUnsafe(1, 0)
    numberGridCopy[0] = [0, 0, 0]
    expect((numberGrid, numberGridCopy))->toEqual((
      [[1, 2, 3], [4, 0, 6], [7, 8, 9]],
      [[0, 0, 0], [4, 0, 6], [7, 8, 9]],
    ))
  })
})
describe("getUnsafe", () => {
  test("returns element for an in-bounds index", () =>
    expect(["cat", "dog", "eel"]->getUnsafe(2))->toEqual("eel")
  )
  testAll("returns undefined for an out of bounds index", list{-1, 3, 5}, index =>
    expect([0, 1, 2]->getUnsafe(index))->toEqual(%raw(`undefined`))
  )
  test("returns undefined for an empty array", () =>
    expect([]->getUnsafe(0))->toEqual(%raw(`undefined`))
  )
})
describe("get", () => {
  test("returns Some for an in-bounds index", () =>
    expect(["cat", "dog", "eel"][2])->toEqual(Some("eel"))
  )
  test("returns None for an out of bounds index", () => expect([0, 1, 2][5])->toEqual(None))
  test("returns None for an empty array", () => expect([][0])->toEqual(None))
})
describe("setUnsafe", () => {
  test("can set a value at an index", () => {
    let numbers = [1, 2, 3]
    numbers->setUnsafe(0, 0)
    expect(numbers)->toEqual([0, 2, 3])
  })

  test("extends the array when setting past the end", () => {
    let numbers = [0, 1, 2]
    numbers->setUnsafe(3, 5)
    expect((Array.length(numbers), numbers[3]))->toEqual((4, Some(5)))
  })
})
describe("set", () => {
  test("can be partially applied to set an element", () => {
    let numbers = [1, 2, 3]
    numbers[2] = 0
    numbers[1] = 0
    expect(numbers)->toEqual([1, 0, 0])
  })
  test("can be partially applied to set an index", () => {
    let animals = ["ant", "bat", "cat"]
    animals[0] = "antelope"
    //    setAt(~index=0, animals, ~value="antelope")
    expect(animals)->toEqual(["antelope", "bat", "cat"])
  })
})

describe("first", () => {
  test("return first element", () => expect(first([1, 2, 3]))->toEqual(Some(1)))
  test("return none from empty array", () => expect(first([]))->toEqual(None))
})

describe("last", () => {
  test("return last element", () => expect(last([1, 2, 3]))->toEqual(Some(3)))
  test("return none from empty array", () => expect(last([]))->toEqual(None))
})

describe("sum", () => {
  test("equals zero for an empty array", () => expect(sum([], module(Int)))->toEqual(0))
  test("adds up the elements on an integer array", () =>
    expect(sum([1, 2, 3], module(Int)))->toEqual(6)
  )
})
describe("filter", () =>
  test("keep elements that [f] returns [true] for", () =>
    expect([1, 2, 3, 4, 5, 6]->filter(Int.isEven))->toEqual([2, 4, 6])
  )
)

describe("filterMap", () =>
  test("keep elements that [f] returns [true] for", () =>
    expect(
      filterMap(
        [3, 4, 5, 6],
        number =>
          if Int.isEven(number) {
            Some(number * number)
          } else {
            None
          },
      ),
    )->toEqual([16, 36])
  )
)

describe("flatMap", () =>
  test("{!map} [f] onto an array and {!flatten} the resulting arrays", () =>
    expect([1, 2, 3]->flatMap(n => [n, n]))->toEqual([1, 1, 2, 2, 3, 3])
  )
)

describe("swap", () =>
  test("switches values at the given indicies", () => {
    let numbers = [1, 2, 3]
    swap(numbers, 1, 2)
    expect(numbers)->toEqual([1, 3, 2])
  })
)
describe("map", () =>
  test("Apply a function [f] to every element in an array", () =>
    expect([1.0, 4.0, 9.0]->map(Math.sqrt))->toEqual([1.0, 2.0, 3.0])
  )
)
describe("mapWithIndex", () =>
  test("equals an array literal of the same value", () =>
    expect([5, 5, 5]->mapWithIndex(\"*"))->toEqual([0, 5, 10])
  )
)
describe("map2", () => {
  test("works the order of arguments to `f` is not important", () =>
    expect(map2([1, 2, 3], [4, 5, 6], \"+"))->toEqual([5, 7, 9])
  )
  test("works the order of `f` is important", () =>
    expect(map2(["alice", "bob", "chuck"], [2, 5, 7, 8], Tuple2.make))->toEqual([
      ("alice", 2),
      ("bob", 5),
      ("chuck", 7),
    ])
  )
})

describe("map3", () =>
  test("maps elements of 3 arrays", () =>
    expect(
      map3(["alice", "bob", "chuck"], [2, 5, 7, 8], [true, false, true, false], Tuple3.make),
    )->toEqual([("alice", 2, true), ("bob", 5, false), ("chuck", 7, true)])
  )
)

describe("partition", () =>
  test("Split an array into a Tuple of arrays", () =>
    expect(partition([1, 2, 3, 4, 5, 6], Int.isOdd))->toEqual(([1, 3, 5], [2, 4, 6]))
  )
)

describe("splitAt", () => {
  test("Divides an array into a Tuple of arrays", () =>
    expect(splitAt([1, 2, 3, 4, 5], ~index=2))->toEqual(([1, 2], [3, 4, 5]))
  )
  test("Split array at array[0]", () =>
    expect(splitAt([1, 2, 3, 4, 5], ~index=0))->toEqual(([], [1, 2, 3, 4, 5]))
  )
})

describe("splitWhen", () => {
  test("Divides an array at the first element f returns true for", () =>
    expect(splitWhen([5, 7, 8, 6, 4], Int.isEven))->toEqual(([5, 7], [8, 6, 4]))
  )
  test("Divides an array at the first element f returns true for", () =>
    expect(splitWhen([5, 7, 8, 7, 4], Int.isEven))->toEqual(([5, 7], [8, 7, 4]))
  )
  test("Divides an array at the first element f returns true for", () =>
    expect(splitWhen(["Ant", "Bat", "Cat"], animal => String.length(animal) > 3))->toEqual((
      ["Ant", "Bat", "Cat"],
      [],
    ))
  )
  test("Divides an array at the first element f returns true for", () =>
    expect(splitWhen([2., Math.Constants.pi, 1.111], Float.isInteger))->toEqual((
      [],
      [2., Math.Constants.pi, 1.111],
    ))
  )
})
describe("flatmap", () =>
  test("flatMap", () => {
    let duplicate = n => [n, n]
    expect([1, 2, 3]->flatMap(duplicate))->toEqual([1, 1, 2, 2, 3, 3])
  })
)
describe("sliding", () => {
  test("size 1", () =>
    expect(sliding([1, 2, 3, 4, 5], ~size=1))->toEqual([[1], [2], [3], [4], [5]])
  )
  test("size 2", () =>
    expect(sliding([1, 2, 3, 4, 5], ~size=2))->toEqual([[1, 2], [2, 3], [3, 4], [4, 5]])
  )
  test("step 3 ", () =>
    expect(sliding([1, 2, 3, 4, 5], ~size=3))->toEqual([[1, 2, 3], [2, 3, 4], [3, 4, 5]])
  )
  test("size 2, step 2", () =>
    expect(sliding([1, 2, 3, 4, 5], ~size=2, ~step=2))->toEqual([[1, 2], [3, 4]])
  )
  test("size 1, step 3", () =>
    expect(sliding([1, 2, 3, 4, 5], ~size=1, ~step=3))->toEqual([[1], [4]])
  )
  test("size 2, step 3", () =>
    expect(sliding([1, 2, 3, 4, 5], ~size=2, ~step=3))->toEqual([[1, 2], [4, 5]])
  )
  test("step 7", () => expect(sliding([1, 2, 3, 4, 5], ~size=7))->toEqual([]))
  test("size <= 0 or step <= 0 returns empty array", () =>
    expect((
      sliding([1, 2, 3], ~size=0),
      sliding([1, 2, 3], ~size=-1),
      sliding([1, 2, 3], ~size=2, ~step=0),
      sliding([1, 2, 3], ~size=2, ~step=-2),
    ))->toEqual(([], [], [], []))
  )
})

describe("joinWith", () => {
  test(
    "Convert an array of strings into a single String, placing [sep] comma between each string in the result",
    () => expect(join(["Ant", "Bat", "Cat"], ", "))->toEqual("Ant, Bat, Cat"),
  )
  test("Convert an empty array of strings into a String, returns an empty string", () =>
    expect(join([], ", "))->toEqual("")
  )
})

describe("count", () => {
  test(
    "returns the number of elements in array of odd and even numbers that isEven returns true for, returns int 2",
    () => expect([1, 3, 4, 8]->count(Int.isEven))->toEqual(2),
  )
  test(
    "returns the number of elements in array of odd numbers that isEven returns true for, returns int 0",
    () => expect([1, 3]->count(Int.isEven))->toEqual(0),
  )
  test(
    "returns the number of elements in an empty array that isEven returns true for, returns int 0",
    () => expect([]->count(Int.isEven))->toEqual(0),
  )
})

describe("find", () => {
  test("returns the first element which `f` returns true for", () =>
    expect([1, 3, 4, 8]->find(Int.isEven))->toEqual(Some(4))
  )
  test("returns `None` if `f` returns false for all elements ", () =>
    expect([0, 2, 4, 8]->find(Int.isOdd))->toEqual(None)
  )
  test("returns `None` for an empty array", () => expect([]->find(Int.isEven))->toEqual(None))
})
describe("findIndex", () => {
  test("returns the first (index,element) tuple which `f` returns true for", () =>
    expect([1, 3, 4, 8]->findIndex((index, number) => index > 2 && Int.isEven(number)))->toEqual(
      Some(3, 8),
    )
  )
  test("returns `None` if `f` returns false for all elements ", () =>
    expect([0, 2, 4, 8]->findIndex((_, _) => false))->toEqual(None)
  )
  test("returns `None` for an empty array", () =>
    expect([]->findIndex((index, number) => index > 2 && Int.isEven(number)))->toEqual(None)
  )
})

describe("includes", () => {
  test("returns true if equal", () => expect(includes([1, 2, 3], 2, \"=="))->toEqual(true))
  test("returns false if not equal", () => expect(includes([1, 5, 3], 2, \"=="))->toEqual(false))
  test("returns false if empty", () => expect(includes([], 2, \"=="))->toEqual(false))
})

describe("minimum", () => {
  test("returns smallest element", () =>
    expect(minimum([1, -2, 3], ~compare=Int.compare))->toEqual(Some(-2))
  )
  test("returns none is empty", () => expect(minimum([], ~compare=Int.compare))->toEqual(None))
})

describe("maximum", () => {
  test("returns largest element", () =>
    expect(maximum([1, -2, 3], ~compare=Int.compare))->toEqual(Some(3))
  )
  test("returns none is empty", () => expect(maximum([], ~compare=Int.compare))->toEqual(None))
})

describe("extent", () => {
  test("returns range", () =>
    expect(extent([1, -2, 3], ~compare=Int.compare))->toEqual(Some(-2, 3))
  )
  test("returns range on single", () =>
    expect(extent([1], ~compare=Int.compare))->toEqual(Some(1, 1))
  )
  test("returns none is empty", () => expect(extent([], ~compare=Int.compare))->toEqual(None))
})

describe("any", () => {
  test("returns false for empty arrays", () => expect(any([], Int.isEven))->toEqual(false))
  test("returns true if at least one of the elements of an array return true for [f]", () =>
    expect(any([1, 3, 4, 5, 7], Int.isEven))->toEqual(true)
  )
  test("returns false if all of the elements of an array return false for [f]", () =>
    expect(any([1, 3, 5, 7], Int.isEven))->toEqual(false)
  )
})
describe("all", () => {
  test("returns true for empty arrays", () => expect([]->all(Int.isEven))->toEqual(true))
  test("returns true if [f] returns true for all elements", () =>
    expect([2, 4]->all(Int.isEven))->toEqual(true)
  )
  test("returns false if a single element fails returns false for [f]", () =>
    expect([2, 3]->all(Int.isEven))->toEqual(false)
  )
})

describe("append", () =>
  test("append", () =>
    expect(append(repeat(~length=2, 42), repeat(~length=3, 81)))->toEqual([42, 42, 81, 81, 81])
  )
)
describe("flatten", () =>
  test("flatten", () => expect(flatten([[1, 2], [3], [4, 5]]))->toEqual([1, 2, 3, 4, 5]))
)

describe("zip", () => {
  test("Combine two arrays by merging each pair of elements into a tuple", () =>
    expect(zip([1, 2, 3, 4, 5], ["Dog", "Eagle", "Ferret"]))->toEqual([
      (1, "Dog"),
      (2, "Eagle"),
      (3, "Ferret"),
    ])
  )
  test("Combine an empty array and another array", () =>
    expect(zip([], ["Dog", "Eagle", "Ferret"]))->toEqual([])
  )
})

describe("unzip", () =>
  test("Decompose an array of tuples into a tuple of arrays", () =>
    expect(unzip([(0, true), (17, false), (1337, true)]))->toEqual((
      [0, 17, 1337],
      [true, false, true],
    ))
  )
)

describe("values", () => {
  test("Return all of the [Some] values from an array of options", () =>
    expect(values([Some("Ant"), None, Some("Cat")]))->toEqual(["Ant", "Cat"])
  )
  test("Return all of the [Some] values from an empty array of options", () =>
    expect(values([]))->toEqual([])
  )
})

describe("compare", () => {
  test(
    "Compare two arrays of unequal length using provided function Int.compare to compare pairs of elements and returns -1",
    () => expect(compare([1, 2, 3], [1, 2, 3, 4], Int.compare))->toEqual(Ordering.less),
  )
  test(
    "Compare two identical arrays using provided function Int.compare to compare pairs of elements and returns 0",
    () => expect(compare([1, 2, 3], [1, 2, 3], Int.compare))->toEqual(Ordering.equal),
  )
  test(
    "Compare two arrays with of the same length and differing elements using provided function Int.compare to compare pairs of elements and returns 1",
    () => expect(compare([1, 2, 5], [1, 2, 3], Int.compare))->toEqual(Ordering.greater),
  )
})

describe("intersperse", () => {
  test("equals an array literal of the same value", () =>
    expect(intersperse(~sep="on", ["turtles", "turtles", "turtles"]))->toEqual([
      "turtles",
      "on",
      "turtles",
      "on",
      "turtles",
    ])
  )
  test("equals an array literal of the same value", () =>
    expect(intersperse(~sep=0, []))->toEqual([])
  )
})

describe("chunksOf", () => {
  test("Split an array into equally sized chunks", () =>
    expect(chunksOf(~size=2, ["#FFBA49", "#9984D4", "#20A39E", "#EF5B5B"]))->toEqual([
      ["#FFBA49", "#9984D4"],
      ["#20A39E", "#EF5B5B"],
    ])
  )
  test("Split an array into equally sized chunks ignoring partial chunks", () =>
    expect(chunksOf(~size=2, ["#FFBA49", "#9984D4", "#20A39E", "#EF5B5B", "#23001E"]))->toEqual([
      ["#FFBA49", "#9984D4"],
      ["#20A39E", "#EF5B5B"],
    ])
  )
  test("Split an empty array into equally sized chunks", () =>
    expect(chunksOf(~size=2, []))->toEqual([])
  )
  test("size <= 0 returns empty array", () =>
    expect((chunksOf(~size=0, [1, 2, 3]), chunksOf(~size=-2, [1, 2, 3])))->toEqual(([], []))
  )
})

describe("slice", () => {
  let numbers = [0, 1, 2, 3, 4]
  let positiveArrayLengths = list{length(numbers), length(numbers) + 1, 1000}

  let negativeArrayLengths = positiveArrayLengths->List.map(Int.negate)

  test("a positive `from`", () => expect(numbers->sliceToEnd(~start=1))->toEqual([1, 2, 3, 4]))
  test("a negative `from`", () => expect(numbers->sliceToEnd(~start=-1))->toEqual([4]))
  testAll("`from` >= `length`", positiveArrayLengths, start =>
    expect(numbers->sliceToEnd(~start))->toEqual([])
  )
  testAll("`from` <= negative `length`", negativeArrayLengths, start =>
    expect(numbers->sliceToEnd(~start))->toEqual(numbers)
  )
  test("a positive `to_`", () => expect(slice(~start=0, ~end=3, numbers))->toEqual([0, 1, 2]))
  test("a negative `to_`", () => expect(slice(~start=1, ~end=-1, numbers))->toEqual([1, 2, 3]))
  testAll("`to_` >= length", positiveArrayLengths, end =>
    expect(slice(~start=0, ~end, numbers))->toEqual(numbers)
  )
  testAll("`to_` <= negative `length`", negativeArrayLengths, end =>
    expect(slice(~start=0, ~end, numbers))->toEqual([])
  )
  test("both `from` and `to_` are negative and `from` < `to_`", () =>
    expect(slice(~start=-2, ~end=-1, numbers))->toEqual([3])
  )
  test("works `from` >= `to_`", () => expect(slice(~start=4, ~end=3, numbers))->toEqual([]))
})
describe("fold", () => {
  test("works for an empty array", () => expect(fold([], ~f=\"++", ~initial=""))->toEqual(""))
  test("works for an ascociative operator", () =>
    expect(fold(~f=\"*", ~initial=1, repeat(~length=4, 7)))->toEqual(2401)
  )
  test("works the order of arguments to `f` is important", () =>
    expect(fold(["a", "b", "c"], ~f=\"++", ~initial=""))->toEqual("abc")
  )
  test("works the order of arguments to `f` is important", () =>
    expect(
      fold(~f=(list, element) => list{element, ...list}, ~initial=list{}, [1, 2, 3]),
    )->toEqual(list{3, 2, 1})
  )
})
describe("foldRight", () => {
  test("works for empty arrays", () => expect(foldRight([], ~f=\"++", ~initial=""))->toEqual(""))
  test("foldRight", () => expect(foldRight(~f=\"+", ~initial=0, repeat(~length=3, 5)))->toEqual(15))
  test("works the order of arguments to `f` is important", () =>
    expect(foldRight(["a", "b", "c"], ~f=\"++", ~initial=""))->toEqual("cba")
  )
  test("works the order of arguments to `f` is important", () =>
    expect(
      foldRight(~f=(list, element) => list{element, ...list}, ~initial=list{}, [1, 2, 3]),
    )->toEqual(list{1, 2, 3})
  )
})
describe("reverse", () =>
  test("alters an array in-place", () => {
    let numbers = [1, 2, 3]
    reverse(numbers)
    expect(numbers)->toEqual([3, 2, 1])
  })
)

describe("sort", () => {
  test("empty list", () => {
    let numbers = []
    sort(numbers, Int.compare)
    expect(numbers)->toEqual([])
  })
  test("one element", () => {
    let numbers = [5]
    sort(numbers, Int.compare)
    expect(numbers)->toEqual([5])
  })
  test("multiple elements", () => {
    let numbers = [5, 6, 8, 3, 6]
    sort(numbers, Int.compare)
    expect(numbers)->toEqual([3, 5, 6, 6, 8])
  })
})

describe("groupBy", () => {
  test("returns an empty map for an empty array", () =>
    expect(TableclothMap.length(Array.groupBy([], module(Int), ~f=String.length)))->toEqual(0)
  )
  test("example test case", () => {
    let animals = ["Ant", "Bear", "Cat", "Dewgong"]
    expect(
      TableclothMap.toList(Array.groupBy(animals, module(Int), ~f=String.length)),
    )->toEqual(list{(3, list{"Cat", "Ant"}), (4, list{"Bear"}), (7, list{"Dewgong"})})
  })
})

describe("take", () => {
  test("returns an empty array when input is empty", () => {
    let result = take([], 2)
    expect(result)->toEqual([])
  })

  test("returns the whole array when input has a single element", () => {
    let result = take([1], 2)
    expect(result)->toEqual([1])
  })

  test("takes the first n elements", () => {
    let result = take([1, 2, 3, 4], 2)
    expect(result)->toEqual([1, 2])
  })

  test("returns an empty array if n is 0", () => {
    let result = take([1, 2, 3, 4], 0)
    expect(result)->toEqual([])
  })

  test("returns the whole array if n is greater than array length", () => {
    let result = take([1, 2, 3, 4], 10)
    expect(result)->toEqual([1, 2, 3, 4])
  })
})

describe("takeExactly", () => {
  test("returns None when input is empty", () => {
    let result = takeExactly([], 2)
    expect(result)->toEqual(None)
  })

  test("returns Some with the whole array when input has a single element", () => {
    let result = takeExactly([1], 1)
    expect(result)->toEqual(Some([1]))
  })

  test("takes exactly n elements", () => {
    let result = takeExactly([1, 2, 3, 4], 2)
    expect(result)->toEqual(Some([1, 2]))
  })

  test("returns None if n is out of bounds", () => {
    let result = takeExactly([1, 2, 3, 4], 10)
    expect(result)->toEqual(None)
  })

  test("returns None if n is negative", () => {
    let result = takeExactly([1, 2, 3, 4], -1)
    expect(result)->toEqual(None)
  })
})

describe("takeWhile", () => {
  test("returns an empty array when input is empty", () => {
    let result = takeWhile([], x => x < 3)
    expect(result)->toEqual([])
  })

  test("returns the whole array when input has a single element and predicate is true", () => {
    let result = takeWhile([1], x => x < 3)
    expect(result)->toEqual([1])
  })

  test("returns an empty array when input has a single element and predicate is false", () => {
    let result = takeWhile([4], x => x < 3)
    expect(result)->toEqual([])
  })

  test("returns elements while the predicate is true", () => {
    let result = takeWhile([1, 2, 3, 4], x => x < 3)
    expect(result)->toEqual([1, 2])
  })

  test("returns an empty array if predicate is always false", () => {
    let result = takeWhile([1, 2, 3, 4], x => false)
    expect(result)->toEqual([])
  })

  test("returns the whole array if predicate is always true", () => {
    let result = takeWhile([1, 2, 3, 4], x => true)
    expect(result)->toEqual([1, 2, 3, 4])
  })
})

describe("drop", () => {
  test("returns an empty array when input is empty", () => {
    let result = drop([], 2)
    expect(result)->toEqual([])
  })

  test("returns an empty array when input has a single element and n is greater than 0", () => {
    let result = drop([1], 1)
    expect(result)->toEqual([])
  })

  test("returns the whole array when input has a single element and n is 0", () => {
    let result = drop([1], 0)
    expect(result)->toEqual([1])
  })

  test("drops the first n elements", () => {
    let result = drop([1, 2, 3, 4], 2)
    expect(result)->toEqual([3, 4])
  })

  test("returns an empty array if n is greater than array length", () => {
    let result = drop([1, 2, 3, 4], 10)
    expect(result)->toEqual([])
  })

  test("returns the whole array if n is 0", () => {
    let result = drop([1, 2, 3, 4], 0)
    expect(result)->toEqual([1, 2, 3, 4])
  })
})

describe("dropExactly", () => {
  test("returns None when input is empty", () => {
    let result = dropExactly([], 2)
    expect(result)->toEqual(None)
  })

  test("returns Some with an empty array when input has a single element and n is 1", () => {
    let result = dropExactly([1], 1)
    expect(result)->toEqual(Some([]))
  })

  test("returns Some with the whole array when input has a single element and n is 0", () => {
    let result = dropExactly([1], 0)
    expect(result)->toEqual(Some([1]))
  })

  test("drops exactly n elements", () => {
    let result = dropExactly([1, 2, 3, 4], 2)
    expect(result)->toEqual(Some([3, 4]))
  })

  test("returns None if n is out of bounds", () => {
    let result = dropExactly([1, 2, 3, 4], 10)
    expect(result)->toEqual(None)
  })

  test("returns None if n is negative", () => {
    let result = dropExactly([1, 2, 3, 4], -1)
    expect(result)->toEqual(None)
  })
})

describe("dropWhile", () => {
  test("returns an empty array when input is empty", () => {
    let result = dropWhile([], x => x < 3)
    expect(result)->toEqual([])
  })

  test("returns an empty array when input has a single element and predicate is true", () => {
    let result = dropWhile([1], x => x < 3)
    expect(result)->toEqual([])
  })

  test("returns the whole array when input has a single element and predicate is false", () => {
    let result = dropWhile([4], x => x < 3)
    expect(result)->toEqual([4])
  })

  test("drops elements while the predicate is true", () => {
    let result = dropWhile([1, 2, 3, 4], x => x < 3)
    expect(result)->toEqual([3, 4])
  })

  test("returns an empty array if predicate is always true", () => {
    let result = dropWhile([1, 2, 3, 4], x => true)
    expect(result)->toEqual([])
  })

  test("returns the whole array if predicate is always false", () => {
    let result = dropWhile([1, 2, 3, 4], x => false)
    expect(result)->toEqual([1, 2, 3, 4])
  })
})

describe("span", () => {
  test("returns a tuple of empty arrays when input is empty", () => {
    let result = span([], x => x < 3)
    expect(result)->toEqual(([], []))
  })

  test(
    "returns a tuple with the whole array and an empty array when all elements satisfy the predicate",
    () => {
      let result = span([1, 2, 3], x => x < 4)
      expect(result)->toEqual(([1, 2, 3], []))
    },
  )

  test(
    "returns a tuple with an empty array and the whole array when no elements satisfy the predicate",
    () => {
      let result = span([1, 2, 3], x => x < 0)
      expect(result)->toEqual(([], [1, 2, 3]))
    },
  )

  test(
    "returns a tuple with the longest prefix satisfying the predicate and the remainder of the array",
    () => {
      let result = span([1, 2, 3, 4, 5], x => x < 3)
      expect(result)->toEqual(([1, 2], [3, 4, 5]))
    },
  )
})

describe("break", () => {
  test("returns a tuple of empty arrays when input is empty", () => {
    let result = break([], x => x < 3)
    expect(result)->toEqual(([], []))
  })

  test(
    "returns a tuple with the whole array and an empty array when no elements satisfy the predicate",
    () => {
      let result = break([1, 2, 3], x => x > 4)
      expect(result)->toEqual(([1, 2, 3], []))
    },
  )

  test(
    "returns a tuple with an empty array and the whole array when all elements satisfy the predicate",
    () => {
      let result = break([1, 2, 3], x => x < 4)
      expect(result)->toEqual(([], [1, 2, 3]))
    },
  )

  test(
    "returns a tuple with the longest prefix not satisfying the predicate and the remainder of the array",
    () => {
      let result = break([1, 2, 3, 4, 5], x => x > 2)
      expect(result)->toEqual(([1, 2], [3, 4, 5]))
    },
  )
})

describe("makeBy", () => {
  test("returns an empty array for length 0", () => {
    expect(makeBy(0, i => i * 2))->toEqual([])
  })

  test("returns an empty array for negative length", () => {
    expect(makeBy(-3, i => i * 2))->toEqual([])
  })

  test("creates a single-element array", () => {
    expect(makeBy(1, i => i + 10))->toEqual([10])
  })

  test("creates an array of multiple elements by index", () => {
    expect(makeBy(4, i => i * 2))->toEqual([0, 2, 4, 6])
  })
})

describe("tails", () => {
  test("returns an array containing only the empty array for empty input", () => {
    expect(tails([]))->toEqual([[]])
  })

  test("returns all suffixes for a single-element array", () => {
    expect(tails([1]))->toEqual([[1], []])
  })

  test("returns all suffixes for a multi-element array", () => {
    expect(tails([1, 2, 3]))->toEqual([[1, 2, 3], [2, 3], [3], []])
  })
})

describe("scanl", () => {
  test("returns a singleton array with the initial value for empty input", () => {
    expect(scanl([], 42, (acc, x) => acc + x))->toEqual([42])
  })

  test("returns initial and accumulated value for a single element", () => {
    expect(scanl([5], 10, (acc, x) => acc + x))->toEqual([10, 15])
  })

  test("accumulates from left to right for a non-commutative operation", () => {
    expect(scanl([1, 2, 3, 4], 100, (acc, x) => acc - x))->toEqual([100, 99, 97, 94, 90])
  })

  test("handles large input without stack overflow", () => {
    let n = 20000
    let input = makeBy(n, _ => 1)
    let result = scanl(input, 0, (acc, x) => acc + x)
    expect((length(result), first(result), last(result)))->toEqual((n + 1, Some(0), Some(n)))
  })
})

describe("unfoldr", () => {
  test("returns an empty array when generator immediately returns None", () => {
    expect(unfoldr(0, _ => None))->toEqual([])
  })

  test("unfolds a single element", () => {
    expect(unfoldr(1, n => n > 0 ? Some((n, n - 1)) : None))->toEqual([1])
  })

  test("unfolds multiple elements in order", () => {
    expect(unfoldr(1, n => n <= 4 ? Some((n * 10, n + 1)) : None))->toEqual([10, 20, 30, 40])
  })

  test("handles large unfold without stack overflow", () => {
    let n = 20000
    let result = unfoldr(0, i => i < n ? Some((i, i + 1)) : None)
    expect((length(result), first(result), last(result)))->toEqual((n, Some(0), Some(n - 1)))
  })
})

describe("transpose", () => {
  test("returns an empty array for empty input", () => {
    expect(transpose([]))->toEqual([])
  })

  test("returns an empty array for a single empty row", () => {
    expect(transpose([[]]))->toEqual([])
  })

  test("returns an empty array for multiple empty rows", () => {
    expect(transpose([[], []]))->toEqual([])
  })

  test("transposes a single row into single-element rows", () => {
    expect(transpose([[1, 2, 3]]))->toEqual([[1], [2], [3]])
  })

  test("transposes a single column into a single row", () => {
    expect(transpose([[1], [2], [3]]))->toEqual([[1, 2, 3]])
  })

  test("transposes a rectangular 2D array", () => {
    expect(transpose([[1, 2, 3], [4, 5, 6]]))->toEqual([[1, 4], [2, 5], [3, 6]])
  })

  test("transposes rows with leading empty rows", () => {
    expect(transpose([[], [1, 2], [3, 4]]))->toEqual([[1, 3], [2, 4]])
  })

  test("transposes ragged rows with decreasing lengths", () => {
    expect(transpose([[1, 2, 3], [4, 5], [6]]))->toEqual([[1, 4, 6], [2, 5], [3]])
  })

  test("transposes ragged rows with increasing lengths", () => {
    expect(transpose([[1], [2, 3]]))->toEqual([[1, 2], [3]])
  })
})

describe("combinationIf2", () => {
  test("returns an empty array when either input is empty", () => {
    expect((
      combinationIf2([], [1, 2], (a, b) => Some((a, b))),
      combinationIf2([1, 2], [], (a, b) => Some((a, b))),
    ))->toEqual(([], []))
  })

  test("returns an empty array when predicate always returns None", () => {
    expect(combinationIf2([1, 2], ["a", "b"], (_, _) => None))->toEqual([])
  })

  test("returns filtered pairs in lexicographic order", () => {
    expect(
      combinationIf2([1, 2, 3], [10, 20], (a, b) => Int.isOdd(a) ? Some((a, b)) : None),
    )->toEqual([(1, 10), (1, 20), (3, 10), (3, 20)])
  })
})

describe("combination2", () => {
  test("returns an empty array when either input is empty", () => {
    expect((
      combination2([], [1, 2], (a, b) => (a, b)),
      combination2([1, 2], [], (a, b) => (a, b)),
    ))->toEqual(([], []))
  })

  test("returns all pairs in lexicographic order", () => {
    expect(combination2([1, 2], ["a", "b", "c"], (a, b) => (a, b)))->toEqual([
      (1, "a"),
      (1, "b"),
      (1, "c"),
      (2, "a"),
      (2, "b"),
      (2, "c"),
    ])
  })
})

describe("combinationIf3", () => {
  test("returns an empty array when any input is empty", () => {
    expect((
      combinationIf3([], [1], [1], (a, b, c) => Some((a, b, c))),
      combinationIf3([1], [], [1], (a, b, c) => Some((a, b, c))),
      combinationIf3([1], [1], [], (a, b, c) => Some((a, b, c))),
    ))->toEqual(([], [], []))
  })

  test("returns an empty array when predicate always returns None", () => {
    expect(combinationIf3([1, 2], [3, 4], [5, 6], (_, _, _) => None))->toEqual([])
  })

  test("returns filtered triples in lexicographic order", () => {
    expect(
      combinationIf3([1, 2], [10, 20], [100, 200], (a, b, c) =>
        a + b == 12 || a + b == 21 ? Some((a, b, c)) : None
      ),
    )->toEqual([(1, 20, 100), (1, 20, 200), (2, 10, 100), (2, 10, 200)])
  })
})

describe("combinationArray3", () => {
  test("returns an empty array when any input is empty", () => {
    expect((
      combinationArray3([], [1], [1], (a, b, c) => (a, b, c)),
      combinationArray3([1], [], [1], (a, b, c) => (a, b, c)),
      combinationArray3([1], [1], [], (a, b, c) => (a, b, c)),
    ))->toEqual(([], [], []))
  })

  test("returns all triples in lexicographic order", () => {
    expect(combinationArray3([1, 2], ["a", "b"], [true, false], (a, b, c) => (a, b, c)))->toEqual([
      (1, "a", true),
      (1, "a", false),
      (1, "b", true),
      (1, "b", false),
      (2, "a", true),
      (2, "a", false),
      (2, "b", true),
      (2, "b", false),
    ])
  })
})

describe("combinationIf4", () => {
  test("returns an empty array when any input is empty", () => {
    expect((
      combinationIf4([], [1], [1], [1], (a, b, c, d) => Some((a, b, c, d))),
      combinationIf4([1], [], [1], [1], (a, b, c, d) => Some((a, b, c, d))),
      combinationIf4([1], [1], [], [1], (a, b, c, d) => Some((a, b, c, d))),
      combinationIf4([1], [1], [1], [], (a, b, c, d) => Some((a, b, c, d))),
    ))->toEqual(([], [], [], []))
  })

  test("returns an empty array when predicate always returns None", () => {
    expect(combinationIf4([1], [2], [3], [4], (_, _, _, _) => None))->toEqual([])
  })

  test("returns filtered quadruples in lexicographic order", () => {
    expect(
      combinationIf4([1, 2], [10, 20], [100], [1000, 2000], (a, b, c, d) =>
        a + b == 21 ? Some((a, b, c, d)) : None
      ),
    )->toEqual([(1, 20, 100, 1000), (1, 20, 100, 2000)])
  })
})

describe("combination4", () => {
  test("returns an empty array when any input is empty", () => {
    expect((
      combination4([], [1], [1], [1], (a, b, c, d) => (a, b, c, d)),
      combination4([1], [], [1], [1], (a, b, c, d) => (a, b, c, d)),
      combination4([1], [1], [], [1], (a, b, c, d) => (a, b, c, d)),
      combination4([1], [1], [1], [], (a, b, c, d) => (a, b, c, d)),
    ))->toEqual(([], [], [], []))
  })

  test("returns all quadruples in lexicographic order", () => {
    expect(combination4([1, 2], ["a", "b"], [true], [0, 1], (a, b, c, d) => (a, b, c, d)))->toEqual([
      (1, "a", true, 0),
      (1, "a", true, 1),
      (1, "b", true, 0),
      (1, "b", true, 1),
      (2, "a", true, 0),
      (2, "a", true, 1),
      (2, "b", true, 0),
      (2, "b", true, 1),
    ])
  })
})

describe("foldl1", () => {
  test("throws an error for an empty array", () => {
    expect(() => foldl1([], (acc, x) => acc + x))->toThrow
  })

  test("returns the sole element for a single-element array without invoking f", () => {
    expect(foldl1([42], (_, _) => 0))->toEqual(42)
  })

  test("folds from left to right for a non-commutative operation", () => {
    expect(foldl1([10, 3, 2], (acc, x) => acc - x))->toEqual(5)
  })

  test("concatenates strings from left to right", () => {
    expect(foldl1(["a", "b", "c"], (acc, x) => acc ++ x))->toEqual("abc")
  })
})

describe("foldr1", () => {
  test("throws an error for an empty array", () => {
    expect(() => foldr1([], (x, acc) => x + acc))->toThrow
  })

  test("returns the sole element for a single-element array without invoking f", () => {
    expect(foldr1([42], (_, _) => 0))->toEqual(42)
  })

  test("folds from right to left with Haskell (item, acc) argument order", () => {
    expect(foldr1([1, 2, 3], (x, acc) => x - acc))->toEqual(2)
  })

  test("concatenates strings preserving right-associated order", () => {
    expect(foldr1(["a", "b", "c"], (x, acc) => x ++ acc))->toEqual("abc")
  })
})

describe("valuesIter", () => {
  test("yields all elements in order", () =>
    expect((Array.fromIterator(valuesIter([])), Array.fromIterator(valuesIter([1, 2, 3]))))->toEqual((
      [],
      [1, 2, 3],
    ))
  )
})

describe("headUnsafe", () => {
  test("returns the first element of a non-empty array", () =>
    expect(headUnsafe([10, 20, 30]))->toEqual(10)
  )
})

describe("lastUnsafe", () => {
  test("returns the last element of a non-empty array", () =>
    expect(lastUnsafe([10, 20, 30]))->toEqual(30)
  )
})

describe("tail", () => {
  test("returns empty array for empty or single-element array", () =>
    expect((tail([]), tail([1])))->toEqual(([], []))
  )
  test("returns all elements after the first", () => expect(tail([1, 2, 3]))->toEqual([2, 3]))
})

describe("init", () => {
  test("returns None for an empty array", () => expect(init([]))->toEqual(None))
  test("returns Some empty array for a single-element array", () =>
    expect(init([1]))->toEqual(Some([]))
  )
  test("returns all elements except the last", () =>
    expect(init([1, 2, 3]))->toEqual(Some([1, 2]))
  )
})

describe("uncons", () => {
  test("returns None for an empty array", () => expect(uncons([]))->toEqual(None))
  test("splits head and tail for a non-empty array", () =>
    expect((uncons([1]), uncons([1, 2, 3])))->toEqual((Some((1, [])), Some((1, [2, 3]))))
  )
})

describe("uniqBy", () => {
  test("returns empty array for empty input", () =>
    expect(uniqBy([], Fun.identity))->toEqual([])
  )
  test("keeps first occurrence per key in order", () =>
    expect(uniqBy(["a", "bb", "c", "dd", "eee"], String.length))->toEqual(["a", "bb", "eee"])
  )
  test("invokes uniqFn once per element even with duplicates", () => {
    let calls = ref(0)
    let input = ["a", "bb", "c", "dd", "eee", "f", "gg"]
    let result = uniqBy(input, s => {
      calls := calls.contents + 1
      String.length(s)
    })
    expect((result, calls.contents))->toEqual((["a", "bb", "eee"], Array.length(input)))
  })
  test("uses structural equality on tuple keys and preserves first occurrence", () => {
    let input = [(1, "a", 10), (2, "b", 20), (1, "a", 30), (2, "b", 40), (1, "b", 50)]
    let result = uniqBy(input, ((k1, k2, _)) => (k1, k2))
    expect(result)->toEqual([(1, "a", 10), (2, "b", 20), (1, "b", 50)])
  })
})

describe("uniq", () => {
  test("returns empty array for empty input", () => expect(uniq([]))->toEqual([]))
  test("removes duplicate elements preserving first occurrence order", () =>
    expect(uniq([1, 2, 1, 3, 2, 4]))->toEqual([1, 2, 3, 4])
  )
})

describe("arrayToOption", () => {
  test("returns None for empty array and Some first element for non-empty array", () =>
    expect((arrayToOption([]), arrayToOption([10, 20])))->toEqual((None, Some(10)))
  )
})

describe("return", () => {
  test("wraps a value in a single-element array", () =>
    expect((return(42), return("hi")))->toEqual(([42], ["hi"]))
  )
})

describe("zipWith", () => {
  test("returns empty array when either input is empty", () =>
    expect((zipWith([], [1, 2], \"+"), zipWith([1, 2], [], \"+")))->toEqual(([], []))
  )
  test("combines pairs up to the shorter array", () =>
    expect(zipWith([1, 2, 3], [10, 20], \"+"))->toEqual([11, 22])
  )
})

describe("liftM2", () => {
  test("returns empty array when either input is empty", () =>
    expect((liftM2(\"+", [], [1, 2]), liftM2(\"+", [1, 2], [])))->toEqual(([], []))
  )
  test("applies binary function to all pairs in Cartesian order", () =>
    expect(liftM2(\"+", [1, 2], [10, 20]))->toEqual([11, 21, 12, 22])
  )
})
