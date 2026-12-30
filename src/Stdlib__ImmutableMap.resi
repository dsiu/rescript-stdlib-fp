/**
  Persistent immutable ordered map backed by an AVL balanced binary search tree.

  Conventions:
  - Data-first, uncurried functions designed for ReScript pipe-first (`->`).
  - Unlabeled primary callbacks; all keys are ordered by `Ordering.t`.
  - Every mutating operation returns a new map sharing unchanged subtrees.
*/

/**
  Total ordering interface for map keys.
*/
module type Ord = {
  type t
  let compare: (t, t) => Ordering.t
}

/**
  Signature of a persistent ordered map specialized to a key type.
*/
module type S = {
  type key
  type t<'v>

  /**
    The empty map.
  */
  let empty: t<'v>

  /**
    `singleton(k, v)` creates a map containing a single binding `(k, v)`.

    @param {key} k - The key.
    @param {'v} v - The value.
    @return {t<'v>} - A single-entry map.
  */
  let singleton: (key, 'v) => t<'v>

  /**
    `fromArray(entries)` builds a balanced map from an array of `(key, value)` pairs.
    When duplicate keys appear, the last entry wins.

    @param {array<(key, 'v)>} entries - The input key-value pairs.
    @return {t<'v>} - A balanced map containing the entries.
  */
  let fromArray: array<(key, 'v)> => t<'v>

  /**
    `fromArrayWith(entries, combine)` builds a balanced map from an array of `(key, value)` pairs,
    combining duplicate keys in array order via `combine(existingValue, newValue)`.

    @param {array<(key, 'v)>} entries - The input key-value pairs.
    @param {('v, 'v) => 'v} combine - Combines `(existingValue, newValue)` on duplicate keys.
    @return {t<'v>} - A balanced map containing the combined entries.
  */
  let fromArrayWith: (array<(key, 'v)>, ('v, 'v) => 'v) => t<'v>

  /**
    `toArray(m)` returns all `(key, value)` pairs in ascending key order.

    @param {t<'v>} m - The map.
    @return {array<(key, 'v)>} - Entries sorted by key.
  */
  let toArray: t<'v> => array<(key, 'v)>

  /**
    `fromList(entries)` builds a balanced map from a list of `(key, value)` pairs.
    When duplicate keys appear, the last entry wins.

    @param {list<(key, 'v)>} entries - The input key-value pairs.
    @return {t<'v>} - A balanced map containing the entries.
  */
  let fromList: list<(key, 'v)> => t<'v>

  /**
    `toList(m)` returns all `(key, value)` pairs in ascending key order.

    @param {t<'v>} m - The map.
    @return {list<(key, 'v)>} - Entries sorted by key.
  */
  let toList: t<'v> => list<(key, 'v)>

  /**
    `size(m)` returns the number of bindings in `m`.

    @param {t<'v>} m - The map.
    @return {int} - The entry count.
  */
  let size: t<'v> => int

  /**
    `isEmpty(m)` returns `true` if `m` contains no bindings.

    @param {t<'v>} m - The map.
    @return {bool} - `true` when empty.
  */
  let isEmpty: t<'v> => bool

  /**
    `get(m, k)` looks up the value associated with `k`.

    @param {t<'v>} m - The map.
    @param {key} k - The key to look up.
    @return {option<'v>} - `Some(value)` if present, or `None`.
  */
  let get: (t<'v>, key) => option<'v>

  /**
    `getOr(m, k, default)` returns the value associated with `k`, or `default` if absent.

    @param {t<'v>} m - The map.
    @param {key} k - The key to look up.
    @param {'v} default - Fallback value when `k` is not in `m`.
    @return {'v} - The stored value or `default`.
  */
  let getOr: (t<'v>, key, 'v) => 'v

  /**
    `has(m, k)` returns `true` if `k` is present in `m`.

    @param {t<'v>} m - The map.
    @param {key} k - The key to test.
    @return {bool} - `true` if `k` is bound in `m`.
  */
  let has: (t<'v>, key) => bool

  /**
    `set(m, k, v)` returns a map with `k` bound to `v`, replacing any prior value.
    Returns `m` unchanged by reference if `k` is already bound to the same value reference.

    @param {t<'v>} m - The map.
    @param {key} k - The key to insert or update.
    @param {'v} v - The value to associate with `k`.
    @return {t<'v>} - The updated map.
  */
  let set: (t<'v>, key, 'v) => t<'v>

  /**
    `delete(m, k)` returns a map without any binding for `k`.
    Returns `m` unchanged by reference if `k` is not present.

    @param {t<'v>} m - The map.
    @param {key} k - The key to remove.
    @return {t<'v>} - The updated map.
  */
  let delete: (t<'v>, key) => t<'v>

  /**
    `update(m, k, f)` inserts, updates, or deletes the binding for `k` according to `f(currentValue)`.

    @param {t<'v>} m - The map.
    @param {key} k - The key to update.
    @param {option<'v> => option<'v>} f - Receives `Some(v)` if bound or `None` if absent; returning `None` deletes the key.
    @return {t<'v>} - The updated map.
  */
  let update: (t<'v>, key, option<'v> => option<'v>) => t<'v>

  /**
    `map(m, f)` transforms every value in `m` with `f` in ascending key order.

    @param {t<'a>} m - The map.
    @param {'a => 'b} f - Value transformation function.
    @return {t<'b>} - A map with the same keys and transformed values.
  */
  let map: (t<'a>, 'a => 'b) => t<'b>

  /**
    `mapWithKey(m, f)` transforms every value in `m` with `f(key, value)` in ascending key order.

    @param {t<'a>} m - The map.
    @param {(key, 'a) => 'b} f - Key-aware value transformation function.
    @return {t<'b>} - A map with the same keys and transformed values.
  */
  let mapWithKey: (t<'a>, (key, 'a) => 'b) => t<'b>

  /**
    `filter(m, pred)` returns a map containing only entries whose value satisfies `pred`.

    @param {t<'v>} m - The map.
    @param {'v => bool} pred - Predicate applied to values.
    @return {t<'v>} - The filtered map.
  */
  let filter: (t<'v>, 'v => bool) => t<'v>

  /**
    `filterWithKey(m, pred)` returns a map containing only entries satisfying `pred(key, value)`.

    @param {t<'v>} m - The map.
    @param {(key, 'v) => bool} pred - Predicate applied to `(key, value)`.
    @return {t<'v>} - The filtered map.
  */
  let filterWithKey: (t<'v>, (key, 'v) => bool) => t<'v>

  /**
    `filterMap(m, f)` applies `f` to each value and keeps entries where `f` returns `Some`.

    @param {t<'a>} m - The map.
    @param {'a => option<'b>} f - Mapping and filtering function.
    @return {t<'b>} - The filtered and mapped map.
  */
  let filterMap: (t<'a>, 'a => option<'b>) => t<'b>

  /**
    `filterMapWithKey(m, f)` applies `f(key, value)` to each entry and keeps `Some` results.

    @param {t<'a>} m - The map.
    @param {(key, 'a) => option<'b>} f - Key-aware mapping and filtering function.
    @return {t<'b>} - The filtered and mapped map.
  */
  let filterMapWithKey: (t<'a>, (key, 'a) => option<'b>) => t<'b>

  /**
    `partition(m, pred)` splits `m` into `(matching, nonMatching)` according to `pred(key, value)`.

    @param {t<'v>} m - The map.
    @param {(key, 'v) => bool} pred - Partition predicate.
    @return {(t<'v>, t<'v>)} - Pair of maps `(trueEntries, falseEntries)`.
  */
  let partition: (t<'v>, (key, 'v) => bool) => (t<'v>, t<'v>)

  /**
    `forEach(m, f)` invokes `f(value)` for each binding in ascending key order.

    @param {t<'v>} m - The map.
    @param {'v => unit} f - Side-effect function.
  */
  let forEach: (t<'v>, 'v => unit) => unit

  /**
    `forEachWithKey(m, f)` invokes `f(key, value)` for each binding in ascending key order.

    @param {t<'v>} m - The map.
    @param {(key, 'v) => unit} f - Side-effect function.
  */
  let forEachWithKey: (t<'v>, (key, 'v) => unit) => unit

  /**
    `reduce(m, init, f)` folds bindings in ascending key order with `f(acc, key, value)`.

    @param {t<'v>} m - The map.
    @param {'acc} init - Initial accumulator.
    @param {('acc, key, 'v) => 'acc} f - Reducer function.
    @return {'acc} - Final accumulator.
  */
  let reduce: (t<'v>, 'acc, ('acc, key, 'v) => 'acc) => 'acc

  /**
    `reduceRight(m, init, f)` folds bindings in descending key order with `f(acc, key, value)`.

    @param {t<'v>} m - The map.
    @param {'acc} init - Initial accumulator.
    @param {('acc, key, 'v) => 'acc} f - Reducer function.
    @return {'acc} - Final accumulator.
  */
  let reduceRight: (t<'v>, 'acc, ('acc, key, 'v) => 'acc) => 'acc

  /**
    `some(m, pred)` returns `true` if at least one entry satisfies `pred(key, value)`.

    @param {t<'v>} m - The map.
    @param {(key, 'v) => bool} pred - Predicate.
    @return {bool} - `true` if any entry matches.
  */
  let some: (t<'v>, (key, 'v) => bool) => bool

  /**
    `every(m, pred)` returns `true` if all entries satisfy `pred(key, value)`.

    @param {t<'v>} m - The map.
    @param {(key, 'v) => bool} pred - Predicate.
    @return {bool} - `true` if all entries match (vacuously `true` for empty maps).
  */
  let every: (t<'v>, (key, 'v) => bool) => bool

  /**
    `find(m, pred)` returns the first `(key, value)` in ascending key order matching `pred`.

    @param {t<'v>} m - The map.
    @param {(key, 'v) => bool} pred - Predicate.
    @return {option<(key, 'v)>} - First matching entry, or `None`.
  */
  let find: (t<'v>, (key, 'v) => bool) => option<(key, 'v)>

  /**
    `unionWith(m1, m2, combine)` merges two maps, resolving duplicate keys with `combine(v1, v2)`.

    @param {t<'v>} m1 - First map.
    @param {t<'v>} m2 - Second map.
    @param {('v, 'v) => 'v} combine - Combines values when a key exists in both maps.
    @return {t<'v>} - The merged map.
  */
  let unionWith: (t<'v>, t<'v>, ('v, 'v) => 'v) => t<'v>

  /**
    `merge(m1, m2, f)` combines two maps key-by-key in ascending order via `f(key, optV1, optV2)`.

    @param {t<'a>} m1 - First map.
    @param {t<'b>} m2 - Second map.
    @param {(key, option<'a>, option<'b>) => option<'c>} f - Produces the output value or `None` to omit the key.
    @return {t<'c>} - The merged map.
  */
  let merge: (t<'a>, t<'b>, (key, option<'a>, option<'b>) => option<'c>) => t<'c>

  /**
    `restrictKeys(m, pred)` keeps only bindings whose key satisfies `pred`.

    @param {t<'v>} m - The map.
    @param {key => bool} pred - Key predicate.
    @return {t<'v>} - The restricted map.
  */
  let restrictKeys: (t<'v>, key => bool) => t<'v>

  /**
    `withoutKeys(m, pred)` removes all bindings whose key satisfies `pred`.

    @param {t<'v>} m - The map.
    @param {key => bool} pred - Key predicate.
    @return {t<'v>} - The map without matching keys.
  */
  let withoutKeys: (t<'v>, key => bool) => t<'v>

  /**
    `minEntry(m)` returns the binding with the smallest key, or `None` if empty.

    @param {t<'v>} m - The map.
    @return {option<(key, 'v)>} - Minimum entry, or `None`.
  */
  let minEntry: t<'v> => option<(key, 'v)>

  /**
    `maxEntry(m)` returns the binding with the largest key, or `None` if empty.

    @param {t<'v>} m - The map.
    @return {option<(key, 'v)>} - Maximum entry, or `None`.
  */
  let maxEntry: t<'v> => option<(key, 'v)>

  /**
    `popMin(m)` removes and returns the binding with the smallest key together with the remaining map.

    @param {t<'v>} m - The map.
    @return {option<((key, 'v), t<'v>)>} - `Some(((minKey, minVal), rest))`, or `None` if empty.
  */
  let popMin: t<'v> => option<((key, 'v), t<'v>)>

  /**
    `popMax(m)` removes and returns the binding with the largest key together with the remaining map.

    @param {t<'v>} m - The map.
    @return {option<((key, 'v), t<'v>)>} - `Some(((maxKey, maxVal), rest))`, or `None` if empty.
  */
  let popMax: t<'v> => option<((key, 'v), t<'v>)>

  /**
    `split(m, k)` splits `m` into `(lesser, valueAtK, greater)` around `k`.

    @param {t<'v>} m - The map.
    @param {key} k - The pivot key.
    @return {(t<'v>, option<'v>, t<'v>)} - Maps of keys `< k`, optional value at `k`, and keys `> k`.
  */
  let split: (t<'v>, key) => (t<'v>, option<'v>, t<'v>)

  /**
    `keys(m)` returns all keys in ascending order.

    @param {t<'v>} m - The map.
    @return {array<key>} - Sorted array of keys.
  */
  let keys: t<'v> => array<key>

  /**
    `values(m)` returns all values in ascending key order.

    @param {t<'v>} m - The map.
    @return {array<'v>} - Array of values ordered by key.
  */
  let values: t<'v> => array<'v>

  /**
    `entries(m)` returns all `(key, value)` pairs in ascending key order.

    @param {t<'v>} m - The map.
    @return {array<(key, 'v)>} - Sorted array of entries.
  */
  let entries: t<'v> => array<(key, 'v)>

  /**
    `equal(m1, m2, eqVal)` returns `true` if `m1` and `m2` have the same keys and `eqVal` holds for every pair of values.

    @param {t<'v>} m1 - First map.
    @param {t<'v>} m2 - Second map.
    @param {('v, 'v) => bool} eqVal - Value equality predicate.
    @return {bool} - `true` when maps are equal.
  */
  let equal: (t<'v>, t<'v>, ('v, 'v) => bool) => bool
}

/**
  Functor creating a persistent ordered map module for any `Ord` key type.
*/
module Make: (Key: Ord) => S with type key = Key.t

/**
  Pre-built persistent map modules for common key types.
*/
module Key: {
  module Int: S with type key = int
  module String: S with type key = string
  module Float: S with type key = float
  module BigInt: S with type key = BigInt.t

  module Tuple2: {
    module IntInt: S with type key = (int, int)
    module IntString: S with type key = (int, string)
    module StringInt: S with type key = (string, int)
    module FloatFloat: S with type key = (float, float)
    module Make: (A: Ord, B: Ord) => S with type key = (A.t, B.t)
  }

  module Tuple3: {
    module IntIntInt: S with type key = (int, int, int)
    module FloatFloatFloat: S with type key = (float, float, float)
    module Make: (A: Ord, B: Ord, C: Ord) => S with type key = (A.t, B.t, C.t)
  }
}
