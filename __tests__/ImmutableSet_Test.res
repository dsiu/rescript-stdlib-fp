open Jest
open Expect

module IntSet = Stdlib__ImmutableSet.Value.Int
module StringSet = Stdlib__ImmutableSet.Value.String
module FloatSet = Stdlib__ImmutableSet.Value.Float
module BigIntSet = Stdlib__ImmutableSet.Value.BigInt
module Tuple2IntInt = Stdlib__ImmutableSet.Value.Tuple2.IntInt
module Tuple2IntString = Stdlib__ImmutableSet.Value.Tuple2.IntString
module Tuple2StringInt = Stdlib__ImmutableSet.Value.Tuple2.StringInt
module Tuple2FloatFloat = Stdlib__ImmutableSet.Value.Tuple2.FloatFloat
module Tuple3IntIntInt = Stdlib__ImmutableSet.Value.Tuple3.IntIntInt
module Tuple3FloatFloatFloat = Stdlib__ImmutableSet.Value.Tuple3.FloatFloatFloat

type user = {
  id: int,
  name: string,
}

module UserSet = Stdlib__ImmutableSet.Make({
  type t = user
  let compare = (a, b) => Int.compare(a.id, b.id)
})

module CustomTuple2 = Stdlib__ImmutableSet.Value.Tuple2.Make(
  {
    type t = string
    let compare = String.compare
  },
  {
    type t = int
    let compare = (a, b) => Int.compare(b, a)
  },
)

module CustomTuple3 = Stdlib__ImmutableSet.Value.Tuple3.Make(
  {
    type t = int
    let compare = Int.compare
  },
  {
    type t = string
    let compare = String.compare
  },
  {
    type t = bool
    let compare = (a, b) =>
      switch (a, b) {
      | (false, true) => Ordering.less
      | (true, false) => Ordering.greater
      | _ => Ordering.equal
      }
  },
)

describe("Stdlib__ImmutableSet.Value.Int", () => {
  describe("empty and singleton", () => {
    test("empty has size 0, isEmpty true, and no min/max", () => {
      let s = IntSet.empty
      expect((
        s->IntSet.size,
        s->IntSet.isEmpty,
        s->IntSet.has(1),
        s->IntSet.min,
        s->IntSet.max,
        s->IntSet.toArray,
        s->IntSet.toList,
      ))->toEqual((0, true, false, None, None, [], list{}))
    })

    test("singleton contains exactly one element", () => {
      let s = IntSet.singleton(42)
      expect((
        s->IntSet.size,
        s->IntSet.isEmpty,
        s->IntSet.has(42),
        s->IntSet.has(0),
        s->IntSet.min,
        s->IntSet.max,
        s->IntSet.toArray,
      ))->toEqual((1, false, true, false, Some(42), Some(42), [42]))
    })
  })

  describe("fromArray, fromList, toArray, toList", () => {
    test("fromArray sorts, deduplicates, and does not mutate input", () => {
      let input = [5, 1, 3, 1, 4, 2, 5, 3]
      let s = IntSet.fromArray(input)
      expect((s->IntSet.toArray, s->IntSet.size, input))->toEqual((
        [1, 2, 3, 4, 5],
        5,
        [5, 1, 3, 1, 4, 2, 5, 3],
      ))
    })

    test("fromArray handles empty and single-element arrays", () => {
      let s0 = IntSet.fromArray([])
      let s1 = IntSet.fromArray([7])
      expect((s0->IntSet.isEmpty, s1->IntSet.toArray))->toEqual((true, [7]))
    })

    test("fromList and toList preserve sorted unique order", () => {
      let s = IntSet.fromList(list{4, 2, 4, 1, 3, 2})
      expect((s->IntSet.toList, s->IntSet.size))->toEqual((list{1, 2, 3, 4}, 4))
    })
  })

  describe("add, delete, toggle, and persistence", () => {
    test("add preserves prior versions and deduplicates", () => {
      let s0 = IntSet.empty
      let s1 = s0->IntSet.add(3)
      let s2 = s1->IntSet.add(1)->IntSet.add(2)
      let s2Dup = s2->IntSet.add(2)
      expect((
        s0->IntSet.toArray,
        s1->IntSet.toArray,
        s2->IntSet.toArray,
        s2Dup === s2,
      ))->toEqual(([], [3], [1, 2, 3], true))
    })

    test("delete removes element without mutating prior version and keeps identity when absent", () => {
      let s = IntSet.fromArray([1, 2, 3, 4, 5])
      let sWithout3 = s->IntSet.delete(3)
      let sAbsent = s->IntSet.delete(99)
      let emptyDel = IntSet.empty->IntSet.delete(1)
      expect((
        s->IntSet.toArray,
        sWithout3->IntSet.toArray,
        sAbsent === s,
        emptyDel->IntSet.isEmpty,
      ))->toEqual(([1, 2, 3, 4, 5], [1, 2, 4, 5], true, true))
    })

    test("toggle adds absent elements and removes present elements persistently", () => {
      let s0 = IntSet.fromArray([1, 2, 3])
      let s1 = s0->IntSet.toggle(4)
      let s2 = s1->IntSet.toggle(2)
      expect((s0->IntSet.toArray, s1->IntSet.toArray, s2->IntSet.toArray))->toEqual((
        [1, 2, 3],
        [1, 2, 3, 4],
        [1, 3, 4],
      ))
    })
  })

  describe("min, max, popMin, popMax, split", () => {
    test("popMin and popMax return None on empty", () => {
      expect((IntSet.empty->IntSet.popMin, IntSet.empty->IntSet.popMax))->toEqual((None, None))
    })

    test("popMin removes smallest element without mutating original", () => {
      let s = IntSet.fromArray([10, 20, 30, 40])
      let popped = s->IntSet.popMin
      let res = switch popped {
      | None => (-1, [])
      | Some((m, rest)) => (m, rest->IntSet.toArray)
      }
      expect((res, s->IntSet.toArray))->toEqual(((10, [20, 30, 40]), [10, 20, 30, 40]))
    })

    test("popMax removes largest element without mutating original", () => {
      let s = IntSet.fromArray([10, 20, 30, 40])
      let popped = s->IntSet.popMax
      let res = switch popped {
      | None => (-1, [])
      | Some((m, rest)) => (m, rest->IntSet.toArray)
      }
      expect((res, s->IntSet.toArray))->toEqual(((40, [10, 20, 30]), [10, 20, 30, 40]))
    })

    test("split partitions around present and absent pivot values", () => {
      let s = IntSet.fromArray([1, 3, 5, 7, 9])
      let (l1, p1, r1) = s->IntSet.split(5)
      let (l2, p2, r2) = s->IntSet.split(4)
      let (l3, p3, r3) = IntSet.empty->IntSet.split(5)
      expect((
        (l1->IntSet.toArray, p1, r1->IntSet.toArray),
        (l2->IntSet.toArray, p2, r2->IntSet.toArray),
        (l3->IntSet.toArray, p3, r3->IntSet.toArray),
      ))->toEqual((([1, 3], true, [7, 9]), ([1, 3], false, [5, 7, 9]), ([], false, [])))
    })
  })

  describe("set algebra", () => {
    let a = IntSet.fromArray([1, 2, 3, 4])
    let b = IntSet.fromArray([3, 4, 5, 6])

    test("union combines elements from both sets", () => {
      expect((
        IntSet.union(a, b)->IntSet.toArray,
        IntSet.union(a, IntSet.empty)->IntSet.toArray,
        IntSet.union(IntSet.empty, b)->IntSet.toArray,
        IntSet.union(a, a)->IntSet.toArray,
      ))->toEqual(([1, 2, 3, 4, 5, 6], [1, 2, 3, 4], [3, 4, 5, 6], [1, 2, 3, 4]))
    })

    test("intersection keeps only common elements", () => {
      let disjoint = IntSet.fromArray([10, 20])
      expect((
        IntSet.intersection(a, b)->IntSet.toArray,
        IntSet.intersection(a, disjoint)->IntSet.toArray,
        IntSet.intersection(a, IntSet.empty)->IntSet.toArray,
        IntSet.intersection(a, a)->IntSet.toArray,
      ))->toEqual(([3, 4], [], [], [1, 2, 3, 4]))
    })

    test("difference keeps elements in first set not in second", () => {
      expect((
        IntSet.difference(a, b)->IntSet.toArray,
        IntSet.difference(b, a)->IntSet.toArray,
        IntSet.difference(a, a)->IntSet.toArray,
        IntSet.difference(a, IntSet.empty)->IntSet.toArray,
      ))->toEqual(([1, 2], [5, 6], [], [1, 2, 3, 4]))
    })

    test("symmetricDifference keeps elements in exactly one set", () => {
      expect((
        IntSet.symmetricDifference(a, b)->IntSet.toArray,
        IntSet.symmetricDifference(a, a)->IntSet.toArray,
        IntSet.symmetricDifference(a, IntSet.empty)->IntSet.toArray,
        IntSet.symmetricDifference(IntSet.empty, b)->IntSet.toArray,
      ))->toEqual(([1, 2, 5, 6], [], [1, 2, 3, 4], [3, 4, 5, 6]))
    })
  })

  describe("predicates, equality, and ordering", () => {
    test("isSubsetOf and isSupersetOf check containment", () => {
      let small = IntSet.fromArray([2, 4])
      let big = IntSet.fromArray([1, 2, 3, 4, 5])
      let other = IntSet.fromArray([2, 6])
      expect((
        IntSet.isSubsetOf(IntSet.empty, big),
        IntSet.isSubsetOf(small, big),
        IntSet.isSubsetOf(big, big),
        IntSet.isSubsetOf(other, big),
        IntSet.isSubsetOf(big, small),
        IntSet.isSupersetOf(big, small),
        IntSet.isSupersetOf(small, big),
      ))->toEqual((true, true, true, false, false, true, false))
    })

    test("isDisjointFrom detects shared elements", () => {
      let evens = IntSet.fromArray([2, 4, 6])
      let odds = IntSet.fromArray([1, 3, 5])
      let mixed = IntSet.fromArray([1, 4, 7])
      expect((
        IntSet.isDisjointFrom(evens, odds),
        IntSet.isDisjointFrom(evens, mixed),
        IntSet.isDisjointFrom(evens, evens),
        IntSet.isDisjointFrom(IntSet.empty, evens),
        IntSet.isDisjointFrom(IntSet.empty, IntSet.empty),
      ))->toEqual((true, false, false, true, true))
    })

    test("equal and compare compare sets lexicographically regardless of insertion order", () => {
      let s1 = IntSet.empty->IntSet.add(3)->IntSet.add(1)->IntSet.add(2)
      let s2 = IntSet.fromArray([1, 2, 3])
      let sPrefix = IntSet.fromArray([1, 2])
      let sGreater = IntSet.fromArray([1, 2, 4])
      expect((
        IntSet.equal(s1, s2),
        IntSet.equal(s1, sPrefix),
        Ordering.isEqual(IntSet.compare(s1, s2)),
        Ordering.isLess(IntSet.compare(sPrefix, s1)),
        Ordering.isGreater(IntSet.compare(s1, sPrefix)),
        Ordering.isLess(IntSet.compare(s1, sGreater)),
        Ordering.isGreater(IntSet.compare(sGreater, s1)),
      ))->toEqual((true, false, true, true, true, true, true))
    })
  })

  describe("higher-order operations", () => {
    let s = IntSet.fromArray([1, 2, 3, 4, 5])

    test("filter and partition preserve sorted order", () => {
      let evens = s->IntSet.filter(x => mod(x, 2) == 0)
      let allKept = s->IntSet.filter(_ => true)
      let (lt3, ge3) = s->IntSet.partition(x => x < 3)
      expect((
        evens->IntSet.toArray,
        allKept === s,
        lt3->IntSet.toArray,
        ge3->IntSet.toArray,
      ))->toEqual(([2, 4], true, [1, 2], [3, 4, 5]))
    })

    test("forEach, reduce, and reduceRight traverse in ascending and descending order", () => {
      let visited = []
      s->IntSet.forEach(x => Array.push(visited, x))
      let leftOrder = s->IntSet.reduce([], (acc, x) => Array.concat(acc, [x]))
      let rightOrder = s->IntSet.reduceRight([], (acc, x) => Array.concat(acc, [x]))
      expect((visited, leftOrder, rightOrder))->toEqual((
        [1, 2, 3, 4, 5],
        [1, 2, 3, 4, 5],
        [5, 4, 3, 2, 1],
      ))
    })

    test("some, every, and find work on non-empty and empty sets", () => {
      expect((
        s->IntSet.some(x => x == 4),
        s->IntSet.some(x => x > 10),
        IntSet.empty->IntSet.some(_ => true),
        s->IntSet.every(x => x > 0),
        s->IntSet.every(x => x < 5),
        IntSet.empty->IntSet.every(_ => false),
        s->IntSet.find(x => x > 2),
        s->IntSet.find(x => x > 10),
      ))->toEqual((true, false, false, true, false, true, Some(3), None))
    })
  })

  describe("large set stress (1,000 elements)", () => {
    test("supports 1,000 sequential inserts, lookups, deletes, and set algebra", () => {
      let n = 1000
      let all = Array.fromInitializer(~length=n, i => i)
      let builtByAdd = all->Array.reduce(IntSet.empty, (acc, x) => acc->IntSet.add(x))
      let builtByFromArray = IntSet.fromArray(all)
      let evens = builtByFromArray->IntSet.filter(x => mod(x, 2) == 0)
      let odds = builtByFromArray->IntSet.filter(x => mod(x, 2) != 0)
      let rejoined = IntSet.union(evens, odds)
      let afterDeletingEvens = evens->IntSet.reduce(builtByAdd, (acc, x) => acc->IntSet.delete(x))
      expect((
        builtByAdd->IntSet.size,
        IntSet.equal(builtByAdd, builtByFromArray),
        IntSet.equal(rejoined, builtByFromArray),
        IntSet.isDisjointFrom(evens, odds),
        IntSet.equal(afterDeletingEvens, odds),
        builtByAdd->IntSet.min,
        builtByAdd->IntSet.max,
      ))->toEqual((1000, true, true, true, true, Some(0), Some(999)))
    })
  })
})

describe("Stdlib__ImmutableSet.Value.String", () => {
  test("sorts strings lexicographically and supports set operations", () => {
    let s1 = StringSet.fromArray(["cherry", "apple", "banana", "apple"])
    let s2 = StringSet.fromArray(["banana", "date"])
    expect((
      s1->StringSet.toArray,
      StringSet.union(s1, s2)->StringSet.toArray,
      StringSet.intersection(s1, s2)->StringSet.toArray,
      StringSet.difference(s1, s2)->StringSet.toArray,
    ))->toEqual((
      ["apple", "banana", "cherry"],
      ["apple", "banana", "cherry", "date"],
      ["banana"],
      ["apple", "cherry"],
    ))
  })
})

describe("Stdlib__ImmutableSet.Value.Float", () => {
  test("handles NaN deterministically as smallest element and deduplicates NaN and -0.0/+0.0", () => {
    let nan = 0.0 /. 0.0
    let posInf = 1.0 /. 0.0
    let negInf = -1.0 /. 0.0
    let s = FloatSet.fromArray([1.5, nan, posInf, 0.0, -0.0, negInf, nan, -2.5])
    let minIsNaN = switch s->FloatSet.min {
    | Some(v) => Float.isNaN(v)
    | None => false
    }
    let afterDelNaN = s->FloatSet.delete(nan)
    expect((
      s->FloatSet.size,
      s->FloatSet.has(nan),
      s->FloatSet.has(0.0),
      s->FloatSet.has(-0.0),
      minIsNaN,
      s->FloatSet.max,
      afterDelNaN->FloatSet.has(nan),
      afterDelNaN->FloatSet.toArray,
    ))->toEqual((6, true, true, true, true, Some(posInf), false, [negInf, -2.5, 0.0, 1.5, posInf]))
  })
})

describe("Stdlib__ImmutableSet.Value.BigInt", () => {
  test("orders arbitrary-precision bigints accurately", () => {
    let s = BigIntSet.fromArray([100000000000000000000n, -5n, 0n, 42n, -5n])
    let s2 = s->BigIntSet.add(100000000000000000001n)->BigIntSet.delete(0n)
    expect((
      s->BigIntSet.toArray,
      s2->BigIntSet.toArray,
      s2->BigIntSet.min,
      s2->BigIntSet.max,
    ))->toEqual((
      [-5n, 0n, 42n, 100000000000000000000n],
      [-5n, 42n, 100000000000000000000n, 100000000000000000001n],
      Some(-5n),
      Some(100000000000000000001n),
    ))
  })
})

describe("Stdlib__ImmutableSet.Value.Tuple2 and Tuple3", () => {
  test("Tuple2.IntInt, IntString, StringInt, FloatFloat, and Make", () => {
    let ii = Tuple2IntInt.fromArray([(2, 1), (1, 3), (1, 2), (2, 1)])
    let is_ = Tuple2IntString.fromArray([(2, "a"), (1, "b"), (1, "a")])
    let si = Tuple2StringInt.fromArray([("b", 1), ("a", 2), ("a", 1)])
    let ff = Tuple2FloatFloat.fromArray([(1.0, 2.0), (1.0, 1.0), (0.5, 9.0)])
    let custom = CustomTuple2.fromArray([("a", 1), ("a", 3), ("a", 2), ("b", 1)])
    expect((
      ii->Tuple2IntInt.toArray,
      is_->Tuple2IntString.toArray,
      si->Tuple2StringInt.toArray,
      ff->Tuple2FloatFloat.toArray,
      custom->CustomTuple2.toArray,
    ))->toEqual((
      [(1, 2), (1, 3), (2, 1)],
      [(1, "a"), (1, "b"), (2, "a")],
      [("a", 1), ("a", 2), ("b", 1)],
      [(0.5, 9.0), (1.0, 1.0), (1.0, 2.0)],
      [("a", 3), ("a", 2), ("a", 1), ("b", 1)],
    ))
  })

  test("Tuple3.IntIntInt, FloatFloatFloat, and Make", () => {
    let iii = Tuple3IntIntInt.fromArray([(1, 2, 3), (1, 2, 1), (1, 1, 9), (1, 2, 3)])
    let fff = Tuple3FloatFloatFloat.fromArray([(1.0, 1.0, 2.0), (1.0, 1.0, 1.0)])
    let custom = CustomTuple3.fromArray([(1, "a", true), (1, "a", false), (1, "b", false)])
    expect((
      iii->Tuple3IntIntInt.toArray,
      fff->Tuple3FloatFloatFloat.toArray,
      custom->CustomTuple3.toArray,
    ))->toEqual((
      [(1, 1, 9), (1, 2, 1), (1, 2, 3)],
      [(1.0, 1.0, 1.0), (1.0, 1.0, 2.0)],
      [(1, "a", false), (1, "a", true), (1, "b", false)],
    ))
  })
})

describe("Stdlib__ImmutableSet.Make custom record", () => {
  test("deduplicates and orders records by custom Ord comparator", () => {
    let alice = {id: 1, name: "Alice"}
    let bob = {id: 2, name: "Bob"}
    let charlie = {id: 3, name: "Charlie"}
    let bobDup = {id: 2, name: "Bob Duplicate"}
    let s = UserSet.fromArray([charlie, alice, bob])->UserSet.add(bobDup)
    expect((
      s->UserSet.size,
      s->UserSet.has({id: 2, name: "Lookup"}),
      s->UserSet.toArray->Array.map(u => u.id),
      s->UserSet.find(u => u.id == 2),
    ))->toEqual((3, true, [1, 2, 3], Some(bob)))
  })
})
