open Jest
open Expect

module IntMap = Stdlib__ImmutableMap.Key.Int
module StringMap = Stdlib__ImmutableMap.Key.String
module FloatMap = Stdlib__ImmutableMap.Key.Float
module BigIntMap = Stdlib__ImmutableMap.Key.BigInt
module Tuple2 = Stdlib__ImmutableMap.Key.Tuple2
module Tuple3 = Stdlib__ImmutableMap.Key.Tuple3

type userId = {org: string, id: int}

module UserIdOrd: Stdlib__ImmutableMap.Ord with type t = userId = {
  type t = userId
  let compare = (a, b) => {
    let c = String.compare(a.org, b.org)
    Ordering.isEqual(c) ? Int.compare(a.id, b.id) : c
  }
}

module UserIdMap = Stdlib__ImmutableMap.Make(UserIdOrd)
module UserIdPairMap = Tuple2.Make(UserIdOrd, UserIdOrd)
module UserIdTripleMap = Tuple3.Make(UserIdOrd, UserIdOrd, UserIdOrd)

describe("Stdlib__ImmutableMap.Key.Int", () => {
  describe("construction and conversions", () => {
    test("empty has size 0 and isEmpty true", () => {
      let m = IntMap.empty
      expect((
        m->IntMap.isEmpty,
        m->IntMap.size,
        m->IntMap.toArray,
        m->IntMap.toList,
        m->IntMap.keys,
        m->IntMap.values,
        m->IntMap.entries,
      ))->toEqual((true, 0, [], list{}, [], [], []))
    })

    test("singleton creates single-entry map", () => {
      let m = IntMap.singleton(42, "answer")
      expect((
        m->IntMap.isEmpty,
        m->IntMap.size,
        m->IntMap.get(42),
        m->IntMap.toArray,
      ))->toEqual((false, 1, Some("answer"), [(42, "answer")]))
    })

    test("fromArray sorts keys and uses last-write-wins for duplicates", () => {
      let input = [(3, "c1"), (1, "a1"), (2, "b"), (1, "a2"), (3, "c2"), (1, "a3")]
      let m = IntMap.fromArray(input)
      expect((m->IntMap.size, m->IntMap.toArray, input))->toEqual((
        3,
        [(1, "a3"), (2, "b"), (3, "c2")],
        [(3, "c1"), (1, "a1"), (2, "b"), (1, "a2"), (3, "c2"), (1, "a3")],
      ))
    })

    test("fromArray handles empty and single-element arrays", () => {
      let m0 = IntMap.fromArray([])
      let m1 = IntMap.fromArray([(7, "seven")])
      expect((m0->IntMap.isEmpty, m1->IntMap.toArray))->toEqual((true, [(7, "seven")]))
    })

    test("fromArrayWith combines duplicate keys in array order", () => {
      let m = IntMap.fromArrayWith(
        [(2, "b1"), (1, "a1"), (2, "b2"), (3, "c"), (1, "a2"), (2, "b3")],
        (existing, next) => existing ++ "+" ++ next,
      )
      expect(m->IntMap.toArray)->toEqual([(1, "a1+a2"), (2, "b1+b2+b3"), (3, "c")])
    })

    test("fromArrayWith handles empty and single-element arrays", () => {
      let m0 = IntMap.fromArrayWith([], (a, b) => a + b)
      let m1 = IntMap.fromArrayWith([(5, 10)], (a, b) => a + b)
      expect((m0->IntMap.isEmpty, m1->IntMap.toArray))->toEqual((true, [(5, 10)]))
    })

    test("fromList and toList round-trip in ascending key order with last-write-wins", () => {
      let m = IntMap.fromList(list{(3, "c"), (1, "a1"), (2, "b"), (1, "a2")})
      expect(m->IntMap.toList)->toEqual(list{(1, "a2"), (2, "b"), (3, "c")})
    })

    test("keys, values, and entries return arrays in ascending key order", () => {
      let m = IntMap.fromArray([(30, "thirty"), (10, "ten"), (20, "twenty")])
      expect((m->IntMap.keys, m->IntMap.values, m->IntMap.entries))->toEqual((
        [10, 20, 30],
        ["ten", "twenty", "thirty"],
        [(10, "ten"), (20, "twenty"), (30, "thirty")],
      ))
    })
  })

  describe("lookup, persistence, and updates", () => {
    test("get, getOr, and has on empty and populated maps", () => {
      let m = IntMap.fromArray([(1, "one"), (3, "three")])
      expect((
        IntMap.empty->IntMap.get(1),
        IntMap.empty->IntMap.getOr(1, "fallback"),
        IntMap.empty->IntMap.has(1),
        m->IntMap.get(1),
        m->IntMap.get(2),
        m->IntMap.getOr(3, "fallback"),
        m->IntMap.getOr(2, "fallback"),
        m->IntMap.has(1),
        m->IntMap.has(2),
      ))->toEqual((None, "fallback", false, Some("one"), None, "three", "fallback", true, false))
    })

    test("set and delete preserve prior versions (persistence)", () => {
      let v0 = IntMap.empty
      let v1 = v0->IntMap.set(2, "two")
      let v2 = v1->IntMap.set(1, "one")->IntMap.set(3, "three")
      let v3 = v2->IntMap.set(2, "TWO")
      let v4 = v3->IntMap.delete(1)
      expect((
        v0->IntMap.toArray,
        v1->IntMap.toArray,
        v2->IntMap.toArray,
        v3->IntMap.toArray,
        v4->IntMap.toArray,
      ))->toEqual((
        [],
        [(2, "two")],
        [(1, "one"), (2, "two"), (3, "three")],
        [(1, "one"), (2, "TWO"), (3, "three")],
        [(2, "TWO"), (3, "three")],
      ))
    })

    test("set and delete return identical reference when no change occurs", () => {
      let val2 = "two"
      let m = IntMap.fromArray([(1, "one"), (2, val2), (3, "three")])
      let sameAfterSet = m->IntMap.set(2, val2)
      let sameAfterDelete = m->IntMap.delete(99)
      let sameEmptyDelete = IntMap.empty->IntMap.delete(1)
      expect((sameAfterSet === m, sameAfterDelete === m, sameEmptyDelete === IntMap.empty))
        ->toEqual((true, true, true))
    })

    test("update inserts, modifies, keeps unchanged, and deletes", () => {
      let m = IntMap.fromArray([(1, 10), (2, 20), (3, 30)])
      let inserted = m->IntMap.update(4, opt =>
        switch opt {
        | None => Some(40)
        | Some(v) => Some(v)
        }
      )
      let modified = m->IntMap.update(2, opt => Option.map(opt, v => v * 10))
      let deleted = m->IntMap.update(1, _ => None)
      let noopMissing = m->IntMap.update(99, _ => None)
      let noopPresent = m->IntMap.update(3, opt => opt)
      expect((
        inserted->IntMap.toArray,
        modified->IntMap.toArray,
        deleted->IntMap.toArray,
        noopMissing === m,
        noopPresent === m,
      ))->toEqual((
        [(1, 10), (2, 20), (3, 30), (4, 40)],
        [(1, 10), (2, 200), (3, 30)],
        [(2, 20), (3, 30)],
        true,
        true,
      ))
    })
  })

  describe("transformations and filtering", () => {
    test("map and mapWithKey transform values in ascending key order", () => {
      let m = IntMap.fromArray([(3, 30), (1, 10), (2, 20)])
      let mapped = m->IntMap.map(v => v + 1)
      let mappedWithKey = m->IntMap.mapWithKey((k, v) => Int.toString(k) ++ ":" ++ Int.toString(v))
      expect((mapped->IntMap.toArray, mappedWithKey->IntMap.toArray))->toEqual((
        [(1, 11), (2, 21), (3, 31)],
        [(1, "1:10"), (2, "2:20"), (3, "3:30")],
      ))
    })

    test("filter and filterWithKey keep matching entries and share when all match", () => {
      let m = IntMap.fromArray([(1, 10), (2, 25), (3, 30), (4, 15)])
      let filtered = m->IntMap.filter(v => v >= 20)
      let filteredWithKey = m->IntMap.filterWithKey((k, v) => mod(k, 2) == 0 && v > 10)
      let allKept = m->IntMap.filter(_ => true)
      expect((filtered->IntMap.toArray, filteredWithKey->IntMap.toArray, allKept === m))->toEqual((
        [(2, 25), (3, 30)],
        [(2, 25), (4, 15)],
        true,
      ))
    })

    test("filterMap and filterMapWithKey map and drop None entries", () => {
      let m = IntMap.fromArray([(1, 10), (2, 20), (3, 30), (4, 40)])
      let fm = m->IntMap.filterMap(v => v > 15 ? Some(v / 10) : None)
      let fmk = m->IntMap.filterMapWithKey((k, v) => mod(k, 2) == 1 ? Some(k + v) : None)
      expect((fm->IntMap.toArray, fmk->IntMap.toArray))->toEqual((
        [(2, 2), (3, 3), (4, 4)],
        [(1, 11), (3, 33)],
      ))
    })

    test("partition splits map into matching and non-matching maps", () => {
      let m = IntMap.fromArray([(1, "a"), (2, "bb"), (3, "ccc"), (4, "d")])
      let (yes, no) = m->IntMap.partition((k, v) => k >= 2 && String.length(v) >= 2)
      expect((yes->IntMap.toArray, no->IntMap.toArray))->toEqual((
        [(2, "bb"), (3, "ccc")],
        [(1, "a"), (4, "d")],
      ))
    })
  })

  describe("iteration, folds, and queries", () => {
    test("forEach and forEachWithKey visit entries in ascending key order", () => {
      let m = IntMap.fromArray([(3, "c"), (1, "a"), (2, "b")])
      let vals = []
      let pairs = []
      m->IntMap.forEach(v => Array.push(vals, v))
      m->IntMap.forEachWithKey((k, v) => Array.push(pairs, (k, v)))
      expect((vals, pairs))->toEqual((["a", "b", "c"], [(1, "a"), (2, "b"), (3, "c")]))
    })

    test("reduce and reduceRight fold in ascending and descending key order", () => {
      let m = IntMap.fromArray([(2, "b"), (1, "a"), (3, "c")])
      let left = m->IntMap.reduce([], (acc, k, v) => Array.concat(acc, [(k, v)]))
      let right = m->IntMap.reduceRight([], (acc, k, v) => Array.concat(acc, [(k, v)]))
      expect((left, right))->toEqual((
        [(1, "a"), (2, "b"), (3, "c")],
        [(3, "c"), (2, "b"), (1, "a")],
      ))
    })

    test("some, every, and find work on empty and populated maps", () => {
      let m = IntMap.fromArray([(1, 10), (2, 20), (3, 30)])
      expect((
        IntMap.empty->IntMap.some((_, _) => true),
        IntMap.empty->IntMap.every((_, _) => false),
        IntMap.empty->IntMap.find((_, _) => true),
        m->IntMap.some((_, v) => v == 20),
        m->IntMap.some((_, v) => v == 99),
        m->IntMap.every((k, v) => v == k * 10),
        m->IntMap.every((_, v) => v < 30),
        m->IntMap.find((_, v) => v >= 20),
        m->IntMap.find((_, v) => v > 100),
      ))->toEqual((false, true, None, true, false, true, false, Some((2, 20)), None))
    })
  })

  describe("set-like map operations", () => {
    test("unionWith combines overlapping keys using combine(v1, v2)", () => {
      let m1 = IntMap.fromArray([(1, "a1"), (2, "b1"), (4, "d1")])
      let m2 = IntMap.fromArray([(2, "b2"), (3, "c2"), (4, "d2"), (5, "e2")])
      let merged = IntMap.unionWith(m1, m2, (v1, v2) => v1 ++ "|" ++ v2)
      let withEmptyLeft = IntMap.unionWith(IntMap.empty, m2, (v1, _) => v1)
      let withEmptyRight = IntMap.unionWith(m1, IntMap.empty, (v1, _) => v1)
      expect((
        merged->IntMap.toArray,
        withEmptyLeft->IntMap.toArray,
        withEmptyRight->IntMap.toArray,
      ))->toEqual((
        [(1, "a1"), (2, "b1|b2"), (3, "c2"), (4, "d1|d2"), (5, "e2")],
        m2->IntMap.toArray,
        m1->IntMap.toArray,
      ))
    })

    test("merge handles left-only, right-only, both, and deletion", () => {
      let m1 = IntMap.fromArray([(1, 10), (2, 20), (3, 30)])
      let m2 = IntMap.fromArray([(2, "two"), (3, "drop"), (4, "four")])
      let res = IntMap.merge(m1, m2, (k, aOpt, bOpt) =>
        switch (aOpt, bOpt) {
        | (Some(_), Some("drop")) => None
        | (Some(a), Some(b)) => Some(Int.toString(k) ++ ":" ++ Int.toString(a) ++ "+" ++ b)
        | (Some(a), None) => Some("L:" ++ Int.toString(a))
        | (None, Some(b)) => Some("R:" ++ b)
        | (None, None) => None
        }
      )
      expect(res->IntMap.toArray)->toEqual([
        (1, "L:10"),
        (2, "2:20+two"),
        (4, "R:four"),
      ])
    })

    test("restrictKeys and withoutKeys filter by key predicate", () => {
      let m = IntMap.fromArray([(1, "a"), (2, "b"), (3, "c"), (4, "d"), (5, "e")])
      let kept = m->IntMap.restrictKeys(k => mod(k, 2) == 0)
      let dropped = m->IntMap.withoutKeys(k => mod(k, 2) == 0)
      expect((kept->IntMap.toArray, dropped->IntMap.toArray))->toEqual((
        [(2, "b"), (4, "d")],
        [(1, "a"), (3, "c"), (5, "e")],
      ))
    })
  })

  describe("ordered operations and equality", () => {
    test("minEntry, maxEntry, popMin, and popMax on empty, single, and multi maps", () => {
      let single = IntMap.singleton(5, "five")
      let multi = IntMap.fromArray([(3, "c"), (1, "a"), (4, "d"), (2, "b")])
      let popSingleMin = single->IntMap.popMin->Option.map(((entry, rest)) => (entry, rest->IntMap.toArray))
      let popSingleMax = single->IntMap.popMax->Option.map(((entry, rest)) => (entry, rest->IntMap.toArray))
      let popMultiMin = multi->IntMap.popMin->Option.map(((entry, rest)) => (entry, rest->IntMap.toArray))
      let popMultiMax = multi->IntMap.popMax->Option.map(((entry, rest)) => (entry, rest->IntMap.toArray))
      expect((
        IntMap.empty->IntMap.minEntry,
        IntMap.empty->IntMap.maxEntry,
        IntMap.empty->IntMap.popMin,
        IntMap.empty->IntMap.popMax,
        multi->IntMap.minEntry,
        multi->IntMap.maxEntry,
        popSingleMin,
        popSingleMax,
        popMultiMin,
        popMultiMax,
      ))->toEqual((
        None,
        None,
        None,
        None,
        Some((1, "a")),
        Some((4, "d")),
        Some(((5, "five"), [])),
        Some(((5, "five"), [])),
        Some(((1, "a"), [(2, "b"), (3, "c"), (4, "d")])),
        Some(((4, "d"), [(1, "a"), (2, "b"), (3, "c")])),
      ))
    })

    test("split partitions around present and absent pivot keys", () => {
      let m = IntMap.fromArray([(1, "a"), (2, "b"), (4, "d"), (5, "e")])
      let (l1, v1, r1) = m->IntMap.split(2)
      let (l2, v2, r2) = m->IntMap.split(3)
      let (l3, v3, r3) = IntMap.empty->IntMap.split(3)
      expect((
        (l1->IntMap.toArray, v1, r1->IntMap.toArray),
        (l2->IntMap.toArray, v2, r2->IntMap.toArray),
        (l3->IntMap.toArray, v3, r3->IntMap.toArray),
      ))->toEqual((
        ([(1, "a")], Some("b"), [(4, "d"), (5, "e")]),
        ([(1, "a"), (2, "b")], None, [(4, "d"), (5, "e")]),
        ([], None, []),
      ))
    })

    test("equal compares regardless of insertion order and detects differences", () => {
      let m1 =
        IntMap.empty
        ->IntMap.set(1, "a")
        ->IntMap.set(2, "b")
        ->IntMap.set(3, "c")
        ->IntMap.set(4, "d")
      let m2 = IntMap.fromArray([(4, "d"), (2, "b"), (1, "a"), (3, "c")])
      let diffVal = m2->IntMap.set(3, "C")
      let diffKey = m2->IntMap.delete(4)->IntMap.set(5, "d")
      let diffSize = m2->IntMap.delete(4)
      let eqStr = (a, b) => a == b
      expect((
        IntMap.equal(IntMap.empty, IntMap.empty, eqStr),
        IntMap.equal(m1, m2, eqStr),
        IntMap.equal(m1, diffVal, eqStr),
        IntMap.equal(m1, diffKey, eqStr),
        IntMap.equal(m1, diffSize, eqStr),
      ))->toEqual((true, true, false, false, false))
    })
  })

  describe("large map stress tests (1,000 elements)", () => {
    test("1,000 sequential insertions, lookups, and deletions maintain order and size", () => {
      let n = 1000
      let rec build = (i, acc) =>
        if i >= n {
          acc
        } else {
          let key = mod(i * 7919, n)
          build(i + 1, acc->IntMap.set(key, key * 2))
        }
      let m = build(0, IntMap.empty)
      let allPresent = Array.fromInitializer(~length=n, i => i)->Array.every(k =>
        m->IntMap.get(k) == Some(k * 2)
      )
      let isSorted = {
        let ks = m->IntMap.keys
        Array.length(ks) == n &&
        Array.fromInitializer(~length=n, i => i)->Array.every(i => Array.getUnsafe(ks, i) == i)
      }
      let rec deleteEvens = (i, acc) =>
        if i >= n {
          acc
        } else {
          deleteEvens(i + 2, acc->IntMap.delete(i))
        }
      let odds = deleteEvens(0, m)
      let oddsValid =
        odds->IntMap.size == n / 2 &&
        odds->IntMap.every((k, v) => mod(k, 2) == 1 && v == k * 2)
      expect((m->IntMap.size, allPresent, isSorted, oddsValid))->toEqual((n, true, true, true))
    })

    test("fromArray with 1,000 reversed entries matches incremental set", () => {
      let n = 1000
      let entries = Array.fromInitializer(~length=n, i => (n - 1 - i, i))
      let bulk = IntMap.fromArray(entries)
      let incremental = Array.reduce(entries, IntMap.empty, (acc, (k, v)) => acc->IntMap.set(k, v))
      expect((
        bulk->IntMap.size,
        bulk->IntMap.minEntry,
        bulk->IntMap.maxEntry,
        IntMap.equal(bulk, incremental, (a, b) => a == b),
      ))->toEqual((n, Some((0, n - 1)), Some((n - 1, 0)), true))
    })
  })
})

describe("Stdlib__ImmutableMap.Key submodules", () => {
  test("Key.String orders lexicographically", () => {
    let m = StringMap.fromArray([("banana", 2), ("apple", 1), ("cherry", 3)])
    expect((m->StringMap.keys, m->StringMap.get("banana")))->toEqual((
      ["apple", "banana", "cherry"],
      Some(2),
    ))
  })

  test("Key.Float handles NaN, -0.0/+0.0, and +/-Infinity deterministically", () => {
    let m =
      FloatMap.empty
      ->FloatMap.set(Float.Constants.positiveInfinity, "posInf")
      ->FloatMap.set(1.5, "onePointFive")
      ->FloatMap.set(Float.Constants.negativeInfinity, "negInf")
      ->FloatMap.set(Float.Constants.nan, "nan1")
      ->FloatMap.set(-0.0, "negZero")
      ->FloatMap.set(0.0, "posZero")
      ->FloatMap.set(Float.Constants.nan, "nan2")
    let orderedValues = m->FloatMap.values
    expect((
      m->FloatMap.size,
      m->FloatMap.get(Float.Constants.nan),
      m->FloatMap.get(-0.0),
      m->FloatMap.get(0.0),
      orderedValues,
    ))->toEqual((
      5,
      Some("nan2"),
      Some("posZero"),
      Some("posZero"),
      ["nan2", "negInf", "posZero", "onePointFive", "posInf"],
    ))
  })

  test("Key.BigInt orders large bigints accurately", () => {
    let a = -9007199254740993n
    let b = 0n
    let c = 9007199254740993n
    let d = 9007199254740994n
    let m = BigIntMap.fromArray([(d, "d"), (b, "b"), (c, "c"), (a, "a")])
    expect((m->BigIntMap.keys, m->BigIntMap.get(c)))->toEqual(([a, b, c, d], Some("c")))
  })

  test("Key.Tuple2.IntInt orders lexicographically", () => {
    let m = Tuple2.IntInt.fromArray([((2, 1), "c"), ((1, 2), "b"), ((1, 1), "a"), ((2, 0), "d")])
    expect(m->Tuple2.IntInt.toArray)->toEqual([
      ((1, 1), "a"),
      ((1, 2), "b"),
      ((2, 0), "d"),
      ((2, 1), "c"),
    ])
  })

  test("Key.Tuple2.IntString and Key.Tuple2.StringInt order lexicographically", () => {
    let m1 = Tuple2.IntString.fromArray([((1, "b"), 2), ((1, "a"), 1), ((0, "z"), 0)])
    let m2 = Tuple2.StringInt.fromArray([(("b", 1), 2), (("a", 2), 1), (("a", 1), 0)])
    expect((m1->Tuple2.IntString.toArray, m2->Tuple2.StringInt.toArray))->toEqual((
      [((0, "z"), 0), ((1, "a"), 1), ((1, "b"), 2)],
      [(("a", 1), 0), (("a", 2), 1), (("b", 1), 2)],
    ))
  })

  test("Key.Tuple2.FloatFloat handles NaN inside tuple keys", () => {
    let nan = Float.Constants.nan
    let m = Tuple2.FloatFloat.fromArray([
      ((1.0, 2.0), "d"),
      ((nan, 1.0), "b"),
      ((nan, nan), "a"),
      ((1.0, nan), "c"),
    ])
    expect((m->Tuple2.FloatFloat.values, m->Tuple2.FloatFloat.get((nan, nan))))->toEqual((
      ["a", "b", "c", "d"],
      Some("a"),
    ))
  })

  test("Key.Tuple3.IntIntInt and Key.Tuple3.FloatFloatFloat order lexicographically", () => {
    let m1 = Tuple3.IntIntInt.fromArray([
      ((1, 2, 1), "c"),
      ((1, 1, 2), "b"),
      ((1, 1, 1), "a"),
      ((0, 9, 9), "z"),
    ])
    let m2 = Tuple3.FloatFloatFloat.fromArray([
      ((1.0, 0.0, 2.0), "b"),
      ((1.0, 0.0, 1.0), "a"),
    ])
    expect((m1->Tuple3.IntIntInt.toArray, m2->Tuple3.FloatFloatFloat.toArray))->toEqual((
      [((0, 9, 9), "z"), ((1, 1, 1), "a"), ((1, 1, 2), "b"), ((1, 2, 1), "c")],
      [((1.0, 0.0, 1.0), "a"), ((1.0, 0.0, 2.0), "b")],
    ))
  })

  test("Make(Ord), Tuple2.Make, and Tuple3.Make support custom record keys", () => {
    let a = {org: "acme", id: 1}
    let b = {org: "acme", id: 2}
    let c = {org: "beta", id: 1}
    let m = UserIdMap.fromArray([(c, "c"), (b, "b"), (a, "a")])
    let m2 = UserIdPairMap.fromArray([((b, a), 2), ((a, b), 1)])
    let m3 = UserIdTripleMap.fromArray([((a, b, c), "abc"), ((a, a, c), "aac")])
    expect((
      m->UserIdMap.keys,
      m->UserIdMap.get({org: "acme", id: 2}),
      m2->UserIdPairMap.values,
      m3->UserIdTripleMap.values,
    ))->toEqual(([a, b, c], Some("b"), [1, 2], ["aac", "abc"]))
  })
})
