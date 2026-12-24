@@warning("-32-26")

@send external valuesIter: array<'a> => Iterator.t<'a> = "values"

let append = Array.concat

let headUnsafe = xs => xs->Array.getUnsafe(0)

let lastUnsafe = xs => xs->Array.getUnsafe(xs->Array.length - 1)

let tail = Array.sliceToEnd(_, ~start=1)

let init = xs => {
  let l = Array.length(xs)
  l == 0 ? None : Some(Array.slice(xs, ~start=0, ~end=l - 1))
}

let uncons = xs => {
  open Array
  switch xs {
  | [] => None
  | _ => Some((getUnsafe(xs, 0), sliceToEnd(xs, ~start=1)))
  }
}

let singleton = Array.make(_, ~length=1)

let makeBy = (length, f) => Array.fromInitializer(~length, f)

let take = (xs, n) => {
  open Array
  let l = length(xs)
  let len = n < 0 ? 0 : l < n ? l : n
  slice(xs, ~start=0, ~end=len)
}

let takeExactly = (xs, n) => {
  open Array
  n < 0 || n > length(xs) ? None : Some(slice(xs, ~start=0, ~end=n))
}

let prefixLength = (xs, f) => {
  let len = Array.length(xs)
  let rec loop = i => {
    switch i < len && f(Array.getUnsafe(xs, i)) {
    | true => loop(i + 1)
    | false => i
    }
  }
  loop(0)
}

let takeWhile = (xs, f) => Array.slice(xs, ~start=0, ~end=prefixLength(xs, f))

let drop = (xs, n) => {
  open Array

  let l = length(xs)
  let start = n < 0 ? 0 : l < n ? l : n
  sliceToEnd(xs, ~start)
}

let dropExactly = (xs, n) => {
  open Array
  n < 0 || n > length(xs) ? None : Some(sliceToEnd(xs, ~start=n))
}

let dropWhile = (xs, f) => Array.sliceToEnd(xs, ~start=prefixLength(xs, f))

let span = (xs, predicateFn) => {
  let i = prefixLength(xs, predicateFn)
  (Array.slice(xs, ~start=0, ~end=i), Array.sliceToEnd(xs, ~start=i))
}

let break = (xs, predicateFn) => {
  span(xs, x => !predicateFn(x))
}

let tails = xs =>
  Array.fromInitializer(~length=Array.length(xs) + 1, i => Array.sliceToEnd(xs, ~start=i))

// let some = (xs, fn) => Belt.Array.someU(xs, fn)

// let keepSome = xs => keepMap(xs, x => x)
//module String = {
//  let joinWith = Garter.Array.String.joinWith
//}

//let intersperse = Garter.Array.intersperse

let uniqBy = (xs, uniqFn) => {
  open Array
  let index = ref(0)
  let arr = []

  while index.contents < length(xs) {
    let value = getUnsafe(xs, index.contents)
    let alreadyAdded = some(arr, x => uniqFn(TableclothFun.identity(x)) == uniqFn(value))

    if !alreadyAdded {
      push(arr, value)
    }

    index := succ(index.contents)
  }

  arr
}

let uniq = xs => uniqBy(xs, TableclothFun.identity)

// use Tablecloth.Array.splitAt
//let splitAt = (xs, offset) =>
//  offset < 0 || offset > length(xs)
//    ? None
//    : Some((slice(xs, ~start=0, ~end=offset), sliceToEnd(xs, ~start=offset)))

//
// scanl [dsiu]
//
// https://kapeli.com/dash_share?docset_file=Haskell&docset_name=Haskell&path=libraries/base-4.17.0.0/Data-List.html%23v:scanl&platform=haskell&repo=Main&version=9.4.3
//
// [1, 2, 3, 4]->Array.scanl(0, \"+") -> [ 0, 1, 3, 6, 10 ]
//
//  []->Array.scanl(42, \"+") -> [ 42 ]/
//
//  [1, 2, 3, 4]->Array.scanl(100, \"-") -> [ 100, 99, 97, 94, 90 ]
//
//  ["a", "b", "c", "d"]->Array.scanl("foo", (rString, nextChar) => nextChar ++ rString)
//  -> [ 'foo', 'afoo', 'bafoo', 'cbafoo', 'dcbafoo' ]
//
let scanl: (array<'b>, 'a, ('a, 'b) => 'a) => array<'a> = (xs, initial, fn) => {
  let len = Array.length(xs)
  let out = Array.make(~length=len + 1, initial)
  let rec loop = (i, acc) => {
    switch i < len {
    | true => {
        let next = fn(acc, Array.getUnsafe(xs, i))
        Array.setUnsafe(out, i + 1, next)
        loop(i + 1, next)
      }
    | false => out
    }
  }
  loop(0, initial)
}

// Array transformations

/* use Array.flatMap instead
let flatMap: (array<'a>, 'a => array<'b>) => array<'b> = (xs, f) => {
  reduce(map(xs, f), [], concat)
}
*/

/**
  flatMap (ie: bind) on Array
 */
let arrayToOption = Array.get(_, 0)

/**
  http://zvon.org/other/haskell/Outputprelude/foldl1_f.html
*/
let foldl1: (array<'a>, ('a, 'a) => 'a) => 'a = (xs, f) => {
  let len = Array.length(xs)
  switch len {
  | 0 => JsError.throwWithMessage("Array.foldl1: empty array")
  | _ => {
      let rec loop = (i, acc) => {
        switch i < len {
        | true => loop(i + 1, f(acc, Array.getUnsafe(xs, i)))
        | false => acc
        }
      }
      loop(1, Array.getUnsafe(xs, 0))
    }
  }
}

/**
  http://zvon.org/other/haskell/Outputprelude/foldr1_f.html
*/
let foldr1: (array<'a>, ('a, 'a) => 'a) => 'a = (xs, f) => {
  let len = Array.length(xs)
  switch len {
  | 0 => JsError.throwWithMessage("Array.foldr1: empty array")
  | _ => {
      let rec loop = (i, acc) => {
        switch i >= 0 {
        | true => loop(i - 1, f(Array.getUnsafe(xs, i), acc))
        | false => acc
        }
      }
      loop(len - 2, Array.getUnsafe(xs, len - 1))
    }
  }
}

let unfoldr: ('b, 'b => option<('a, 'b)>) => array<'a> = (initial, f) => {
  let acc = []
  let rec loop = seed => {
    switch f(seed) {
    | None => acc
    | Some((x, y)) => {
        Array.push(acc, x)
        loop(y)
      }
    }
  }
  loop(initial)
}

let return = x => [x]

let transpose = a => {
  let rows = Array.length(a)
  switch rows {
  | 0 => []
  | _ => {
      let firstLen = Array.length(Array.getUnsafe(a, 0))
      let rec scanShape = (r, maxCols, rectangular) => {
        switch r < rows {
        | false => (maxCols, rectangular)
        | true => {
            let len = Array.length(Array.getUnsafe(a, r))
            let nextMax = len > maxCols ? len : maxCols
            scanShape(r + 1, nextMax, rectangular && len == firstLen)
          }
        }
      }
      switch scanShape(1, firstLen, true) {
      | (0, _) => []
      | (maxCols, true) =>
        Array.fromInitializer(~length=maxCols, c =>
          Array.fromInitializer(~length=rows, r => Array.getUnsafe(Array.getUnsafe(a, r), c))
        )
      | (maxCols, false) =>
        Array.fromInitializer(~length=maxCols, c => {
          let col = []
          for r in 0 to rows - 1 {
            let row = Array.getUnsafe(a, r)
            if c < Array.length(row) {
              Array.push(col, Array.getUnsafe(row, c))
            }
          }
          col
        })
      }
    }
  }
}

let zipWith = TableclothArray.map2

//
// https://gist.github.com/NicolasT/3789670
//
// Operator lifting
// Not adding type info here since these should be generic
//liftM2 :: (a -> b -> c) -> m a -> m b -> m c
let liftM2 = (f, m1, m2) => {
  open Array
  m1->flatMap(x1 => m2->flatMap(x2 => return(f(x1, x2))))
}

//  These become :: (int, int) cont -> (int, int) cont -> (int, int) cont
//let (-!) = liftM2 (-)
//let (+!) = liftM2 (+)
//let ( *! ) = liftM2 ( * )

// TODO: the following combinationIfs can be expressed in LiftM2

/**
  apply f(x,y) for each x in a and each y in b ONLY if f(x,y) returns Some()
  returns result in array
*/
let combinationIf2: (array<'a>, array<'b>, ('a, 'b) => option<'r>) => array<'r> = (a, b, f) => {
  let ret = []
  let lenA = Array.length(a)
  let lenB = Array.length(b)
  for i in 0 to lenA - 1 {
    let x = Array.getUnsafe(a, i)
    for j in 0 to lenB - 1 {
      switch f(x, Array.getUnsafe(b, j)) {
      | Some(r) => Array.push(ret, r)
      | None => ()
      }
    }
  }
  ret
}

/**
  apply f(x,y) for each x in a and and each y in b
  returns result in array
*/
let combination2: (array<'a>, array<'b>, ('a, 'b) => 'r) => array<'r> = (a, b, f) => {
  combinationIf2(a, b, (x, y) => Some(f(x, y)))
}

/**
  apply f(x,y,z) for each x in a, each y in b, and each z in c ONLY if f(x,y,z) returns Some()
  returns result in array
*/
let combinationIf3: (array<'a>, array<'b>, array<'c>, ('a, 'b, 'c) => option<'r>) => array<'r> = (
  a,
  b,
  c,
  f,
) => {
  let ret = []
  let lenA = Array.length(a)
  let lenB = Array.length(b)
  let lenC = Array.length(c)
  for i in 0 to lenA - 1 {
    let x = Array.getUnsafe(a, i)
    for j in 0 to lenB - 1 {
      let y = Array.getUnsafe(b, j)
      for k in 0 to lenC - 1 {
        switch f(x, y, Array.getUnsafe(c, k)) {
        | Some(r) => Array.push(ret, r)
        | None => ()
        }
      }
    }
  }
  ret
}

/**
  apply f(x,y,z) for each x in a, y in b, z in c
  returns result in array
*/
let combinationArray3: (array<'a>, array<'b>, array<'c>, ('a, 'b, 'c) => 'r) => array<'r> = (
  a,
  b,
  c,
  f,
) => {
  combinationIf3(a, b, c, (x, y, z) => Some(f(x, y, z)))
}

/**
  apply f(x,y,z,w) for each x in a, each y in b, each z in c, and each w in d, ONLY if f(x,y,z,w) returns Some()
  returns result in array
*/
let combinationIf4: (
  array<'a>,
  array<'b>,
  array<'c>,
  array<'d>,
  ('a, 'b, 'c, 'd) => option<'e>,
) => array<'e> = (a, b, c, d, f) => {
  let ret = []
  let lenA = Array.length(a)
  let lenB = Array.length(b)
  let lenC = Array.length(c)
  let lenD = Array.length(d)
  for i in 0 to lenA - 1 {
    let x = Array.getUnsafe(a, i)
    for j in 0 to lenB - 1 {
      let y = Array.getUnsafe(b, j)
      for k in 0 to lenC - 1 {
        let z = Array.getUnsafe(c, k)
        for l in 0 to lenD - 1 {
          switch f(x, y, z, Array.getUnsafe(d, l)) {
          | Some(r) => Array.push(ret, r)
          | None => ()
          }
        }
      }
    }
  }
  ret
}

/**
  apply f(x,y,z) for each x in a, y in b, z in c, w in d
  returns result in array
*/
let combination4: (
  array<'a>,
  array<'b>,
  array<'c>,
  array<'d>,
  ('a, 'b, 'c, 'd) => 'r,
) => array<'r> = (a, b, c, d, f) => {
  combinationIf4(a, b, c, d, (x, y, z, w) => Some(f(x, y, z, w)))
}
