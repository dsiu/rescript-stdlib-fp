/**
  Persistent immutable ordered set backed by an AVL tree (`Ordering.t`).

  Conventions:
  - Data-first, uncurried functions designed for ReScript pipe-first (`->`).
  - Unlabeled primary callbacks and initial accumulators.
  - Fold callback order: `reduce` (ascending) and `reduceRight` (descending) both pass `(acc, item)`.
  - Every mutating-named operation (`add`, `delete`, `toggle`, `popMin`, `popMax`) returns a new
    set without modifying prior versions.
*/

module type Ord = {
  type t
  let compare: (t, t) => Ordering.t
}

module type S = {
  type a
  type t

  /**
    The empty set.
  */
  let empty: t

  /**
    `singleton(x)` creates a set containing only `x`.
  */
  let singleton: a => t

  /**
    `fromArray(arr)` builds a balanced set from `arr` without mutating `arr`.
  */
  let fromArray: array<a> => t

  /**
    `toArray(set)` returns the elements of `set` in ascending sorted order.
  */
  let toArray: t => array<a>

  /**
    `fromList(xs)` builds a set from a list of elements.
  */
  let fromList: list<a> => t

  /**
    `toList(set)` returns the elements of `set` as a list in ascending sorted order.
  */
  let toList: t => list<a>

  /**
    `size(set)` returns the number of elements in `set`.
  */
  let size: t => int

  /**
    `isEmpty(set)` returns `true` if `set` has no elements.
  */
  let isEmpty: t => bool

  /**
    `has(set, x)` returns `true` if `x` is a member of `set`.
  */
  let has: (t, a) => bool

  /**
    `add(set, x)` returns a set containing all elements of `set` plus `x`.
    Returns `set` unchanged if `x` is already present.
  */
  let add: (t, a) => t

  /**
    `delete(set, x)` returns a set with `x` removed.
    Returns `set` unchanged if `x` is absent.
  */
  let delete: (t, a) => t

  /**
    `toggle(set, x)` removes `x` if present, or adds `x` if absent.
  */
  let toggle: (t, a) => t

  /**
    `union(s1, s2)` returns the set of elements in `s1` or `s2`.
  */
  let union: (t, t) => t

  /**
    `intersection(s1, s2)` returns the set of elements in both `s1` and `s2`.
  */
  let intersection: (t, t) => t

  /**
    `difference(s1, s2)` returns the set of elements in `s1` that are not in `s2`.
  */
  let difference: (t, t) => t

  /**
    `symmetricDifference(s1, s2)` returns the set of elements in either `s1` or `s2`, but not both.
  */
  let symmetricDifference: (t, t) => t

  /**
    `isSubsetOf(s1, s2)` returns `true` if every element of `s1` is in `s2`.
  */
  let isSubsetOf: (t, t) => bool

  /**
    `isSupersetOf(s1, s2)` returns `true` if every element of `s2` is in `s1`.
  */
  let isSupersetOf: (t, t) => bool

  /**
    `isDisjointFrom(s1, s2)` returns `true` if `s1` and `s2` share no elements.
  */
  let isDisjointFrom: (t, t) => bool

  /**
    `equal(s1, s2)` returns `true` if `s1` and `s2` contain the exact same elements.
  */
  let equal: (t, t) => bool

  /**
    `compare(s1, s2)` lexicographically compares `s1` and `s2` in ascending element order.
  */
  let compare: (t, t) => Ordering.t

  /**
    `min(set)` returns the smallest element of `set`, or `None` if empty.
  */
  let min: t => option<a>

  /**
    `max(set)` returns the largest element of `set`, or `None` if empty.
  */
  let max: t => option<a>

  /**
    `popMin(set)` returns `Some((minElem, rest))`, or `None` if empty.
  */
  let popMin: t => option<(a, t)>

  /**
    `popMax(set)` returns `Some((maxElem, rest))`, or `None` if empty.
  */
  let popMax: t => option<(a, t)>

  /**
    `split(set, x)` returns `(less, present, greater)` where `less` contains elements `< x`,
    `present` is `true` if `x` was in `set`, and `greater` contains elements `> x`.
  */
  let split: (t, a) => (t, bool, t)

  /**
    `filter(set, pred)` returns the subset of elements satisfying `pred`.
  */
  let filter: (t, a => bool) => t

  /**
    `partition(set, pred)` returns `(matching, nonMatching)`.
  */
  let partition: (t, a => bool) => (t, t)

  /**
    `forEach(set, f)` invokes `f` on each element in ascending order.
  */
  let forEach: (t, a => unit) => unit

  /**
    `reduce(set, init, f)` folds elements in ascending order with `f(acc, item)`.
  */
  let reduce: (t, 'acc, ('acc, a) => 'acc) => 'acc

  /**
    `reduceRight(set, init, f)` folds elements in descending order with `f(acc, item)`.
  */
  let reduceRight: (t, 'acc, ('acc, a) => 'acc) => 'acc

  /**
    `some(set, pred)` returns `true` if at least one element satisfies `pred`.
  */
  let some: (t, a => bool) => bool

  /**
    `every(set, pred)` returns `true` if all elements satisfy `pred` (vacuously `true` for empty).
  */
  let every: (t, a => bool) => bool

  /**
    `find(set, pred)` returns the smallest element satisfying `pred`, or `None`.
  */
  let find: (t, a => bool) => option<a>
}

module Make: (Elem: Ord) => S with type a = Elem.t

module Value: {
  module Int: S with type a = int
  module String: S with type a = string
  module Float: S with type a = float
  module BigInt: S with type a = BigInt.t

  module Tuple2: {
    module Make: (A: Ord, B: Ord) => S with type a = (A.t, B.t)

    module IntInt: S with type a = (int, int)
    module IntString: S with type a = (int, string)
    module StringInt: S with type a = (string, int)
    module FloatFloat: S with type a = (float, float)
  }

  module Tuple3: {
    module Make: (A: Ord, B: Ord, C: Ord) => S with type a = (A.t, B.t, C.t)

    module IntIntInt: S with type a = (int, int, int)
    module FloatFloatFloat: S with type a = (float, float, float)
  }
}
