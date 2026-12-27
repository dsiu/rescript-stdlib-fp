module L = List

open L

//
// my own
// Basic Functions
//
//let append = L.concat
// let head = getExn(_, 0)
//let last = a => getExn(a, a->L.length - 1)
// let tail = sliceToEnd(1)
// let init =
// let uncons =
//let singleton = make(1, _)

//let flatMap = (xs, f) => {
//  reduce(map(xs, f), list{}, concat)
//}

let listToOption = l => {
  switch l {
  | list{} => None
  | list{h, ..._} => Some(h)
  }
}

let foldl1: (list<'a>, ('a, 'a) => 'a) => 'a = (xs, f) =>
  switch xs {
  | list{} => JsError.throwWithMessage("List.foldl1: empty list")
  | list{init, ...rest} => rest->reduce(init, f)
  }

let foldr1: (list<'a>, ('a, 'a) => 'a) => 'a = (xs, f) =>
  switch xs->reverse {
  | list{} => JsError.throwWithMessage("List.foldr1: empty list")
  | list{init, ...rest} => rest->reduce(init, (acc, x) => f(x, acc))
  }

//
// ref: https://hackage.haskell.org/package/base-4.19.0.0/docs/src/Data.OldList.html#local-6989586621679700075
// todo: needs tests
//
let transpose = a => {
  let rec extractColumn = (rows, hds, tls) =>
    switch rows {
    | list{} => (L.reverse(hds), L.reverse(tls))
    | list{list{}, ...rest} => extractColumn(rest, hds, tls)
    | list{list{x}, ...rest} => extractColumn(rest, list{x, ...hds}, tls)
    | list{list{x, ...xs}, ...rest} => extractColumn(rest, list{x, ...hds}, list{xs, ...tls})
    }

  let rec loop = (rows, acc) =>
    switch rows {
    | list{} => L.reverse(acc)
    | _ =>
      let (col, nextRows) = extractColumn(rows, list{}, list{})
      switch col {
      | list{} => L.reverse(acc)
      | _ => loop(nextRows, list{col, ...acc})
      }
    }

  loop(a, list{})
}

let zipWith = TableclothList.map2

/**
  apply f(x,y) for each x in a and each y in b ONLY if f(x,y) returns Some()
  returns result in list
*/
let combinationIf2: (list<'a>, list<'b>, ('a, 'b) => option<'c>) => list<'c> = (a, b, f) => {
  a
  ->reduce(list{}, (acc, x) => {
    b->reduce(acc, (acc, y) => {
      switch f(x, y) {
      | Some(r) => list{r, ...acc}
      | None => acc
      }
    })
  })
  ->reverse
}

/**
  apply f(x,y) for each x in a and and each y in b
  returns result in list
*/
let combination2: (list<'a>, list<'b>, ('a, 'b) => 'c) => list<'c> = (a, b, f) => {
  combinationIf2(a, b, (x, y) => Some(f(x, y)))
}

// Iterate / Unfold2
// ref: https://thealmarty.com/2018/12/18/using-unfolds-to-iterate-in-haskell-and-ocaml/

// The unfold function takes a seed (b), a predicate (p), and a step function (g).
let unfold = (b, p, g) => {
  let rec loop = (acc, seed) =>
    if p(seed) {
      L.reverse(acc)
    } else {
      let (a, nextSeed) = g(seed)
      loop(list{a, ...acc}, nextSeed)
    }

  loop(list{}, b)
}

// The iterate function takes in a function (f), and uses the unfold function with p and g passed. b
// is to be passed.

// This function is equivalent to the Haskell iterate function.
// nOops!  We get a stack overflow error!  Because OCaml is eager by default, it tells us that there
// is a never ending loop as it runs out of stack.  If we give unfold a predicate, the list can end:

// let iterate = (seed, f) => seed->unfold(_ => false, x => (x, f(x)))

/* Giving unfold a predicate of x > 20 returns a list. */
// let iterate_p = (seed, f) => seed->unfold(x => x > 20, x => (x, f(x)))
