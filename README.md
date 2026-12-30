# rescript-stdlib-fp

Functional programming extensions for the ReScript v12 standard library.

## Conventions

This library extends ReScript v12 `Stdlib` with Haskell and OCaml style utilities. Follow these rules in every module outside `src/Tablecloth/` (which is slated for removal).

### Calling convention and argument order

- **Data-first for data modules.** Functions in `Array`, `List`, `Option`, `Result`, `String`, `Map`, and `Set` take the collection or value first so pipe-first (`->`) works without `_` placeholders.
- **Uncurried by default.** Data module functions take flat uncurried arguments, matching ReScript v12 `Stdlib`. Use `_` for single-slot placeholders (such as `Array.map(_, f)`) and trailing `...` for partial application of remaining arguments (such as `Int.fromString(~radix=10, ...)`).
- **Staged arrows for function combinators.** Combinators in `Function` whose job is to construct a new function (`compose`, `andThen`, `flow`, `pipe`, `on`, `flip`, `const`, `complement`, `applyWhen`) use 2-step staged arrows so you can pass them directly to higher-order functions like `Array.map(compose(f, g))` and `Array.toSorted(on(Int.compare, fst))` without `_` or `...`. `flow` and `pipe` (and `flow3`/`flow4`, `pipe3`/`pipe4`) are aliases for `andThen` (`andThen3`/`andThen4`). When composing with binary `andThen` without immediately invoking the result, use pipe-first (`f->andThen(g)`). Call fixed-arity `andThen3` and `andThen4` directly (`andThen3(f, g, h)`) so all stages stay together.
- **Unlabeled primary callbacks.** Keep primary callbacks and initial accumulators unlabeled, matching ReScript v12 `Stdlib`. Use labeled arguments only to disambiguate parameters with the same type, such as `~start`, `~end`, `~sep`, or `~by`.

### Fold callback argument order

The function name determines the callback signature.

| Family | Traversal | Callback order | Example |
| --- | --- | --- | --- |
| `reduce` | Left to right | `(acc, item) => acc` | `Array.reduce([1, 2, 3], 0, (acc, x) => acc - x)` |
| `reduceRight`, `reduceReverse` | Right to left | `(acc, item) => acc` | ReScript Stdlib / JS convention |
| `foldl1` | Left to right | `(acc, item) => acc` | `Array.foldl1([10, 3, 2], (acc, x) => acc - x) == 5` |
| `foldr1` | Right to left | `(item, acc) => acc` | `Array.foldr1([1, 2, 3], (x, acc) => x - acc) == 2` |

Use `reduceRight` or `reduceReverse` when you want ReScript/JS `(acc, item)` semantics. Use `foldr1` when you want Haskell/OCaml right-associated `(item, acc)` semantics (`f(x1, f(x2, x3))`).

## Maps and sets

This package exposes two families of maps and sets. Pick one based on mutability and ordering needs.

- **`StdlibFp.Map` and `StdlibFp.Set`.** Mutable wrappers over JavaScript `Map` and `Set`. Use them by default for O(1) average lookup and update in local state or imperative loops. Compound keys serialize through `Serializable`.
- **`StdlibFp.Immutable.Map` and `StdlibFp.Immutable.Set`.** Persistent ordered AVL trees with O(log n) lookup, update, and structural sharing. Use them when you need value semantics, retained historical snapshots, ordered operations (`minEntry`/`maxEntry` on `Map`, `min`/`max` on `Set`, `popMin`, `popMax`, `split`), or custom `Ordering.t` key ordering without serialization.

Both persistent modules ship pre-built specializations for `Int`, `String`, `Float`, `BigInt`, `Tuple2`, and `Tuple3` under `Immutable.Map.Key` and `Immutable.Set.Value`, plus `Make(Ord)` functors for custom types.

```rescript
open StdlibFp

// Built-in compound key
module CoordMap = Immutable.Map.Key.Tuple2.IntInt

let grid0 = CoordMap.empty->CoordMap.set((0, 0), "start")
let grid1 = grid0->CoordMap.set((1, 0), "wall")
// grid0 still contains only (0, 0). grid1 shares its unchanged subtrees.

// Custom key ordering
module UserId = {
  type t = {tenant: string, id: int}

  let compare = (a, b) => {
    let byTenant = String.compare(a.tenant, b.tenant)
    Ordering.isEqual(byTenant) ? Int.compare(a.id, b.id) : byTenant
  }
}

module UserMap = Immutable.Map.Make(UserId)
module UserSet = Immutable.Set.Make(UserId)
```

## References

- [ReScript Standard Library](https://rescript-lang.org/docs/manual/latest/api/stdlib)
- [Haskell Data.List](https://hackage.haskell.org/package/base/docs/Data-List.html)
- [Tablecloth](https://www.tablecloth.dev) (originally based on commit `06cd10276c62a7ccca0d6aa11c0f39413507cb22`)
- [Relude](https://github.com/reazen/relude)
- [Bastet](https://github.com/Risto-Stevcev/bastet)
- [Garter](https://github.com/green-labs/garter)
- [ts-belt](https://mobily.github.io/ts-belt/docs/)
- [ReScript Extras](https://github.com/jmagaram/rescript-extras)
