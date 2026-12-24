// from haskell
let fromMaybe = Option.getOr

module A = Stdlib__Array
// from haskell
let arrayToMaybe = A.get(_, 0)

module L = Stdlib__List
// from haskell
let listToMaybe = L.get(_, 0)
