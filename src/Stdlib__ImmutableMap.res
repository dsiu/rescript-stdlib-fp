module type Ord = {
  type t
  let compare: (t, t) => Ordering.t
}

module type S = {
  type key
  type t<'v>

  let empty: t<'v>
  let singleton: (key, 'v) => t<'v>
  let fromArray: array<(key, 'v)> => t<'v>
  let fromArrayWith: (array<(key, 'v)>, ('v, 'v) => 'v) => t<'v>
  let toArray: t<'v> => array<(key, 'v)>
  let fromList: list<(key, 'v)> => t<'v>
  let toList: t<'v> => list<(key, 'v)>

  let size: t<'v> => int
  let isEmpty: t<'v> => bool
  let get: (t<'v>, key) => option<'v>
  let getOr: (t<'v>, key, 'v) => 'v
  let has: (t<'v>, key) => bool
  let set: (t<'v>, key, 'v) => t<'v>
  let delete: (t<'v>, key) => t<'v>
  let update: (t<'v>, key, option<'v> => option<'v>) => t<'v>

  let map: (t<'a>, 'a => 'b) => t<'b>
  let mapWithKey: (t<'a>, (key, 'a) => 'b) => t<'b>
  let filter: (t<'v>, 'v => bool) => t<'v>
  let filterWithKey: (t<'v>, (key, 'v) => bool) => t<'v>
  let filterMap: (t<'a>, 'a => option<'b>) => t<'b>
  let filterMapWithKey: (t<'a>, (key, 'a) => option<'b>) => t<'b>
  let partition: (t<'v>, (key, 'v) => bool) => (t<'v>, t<'v>)

  let forEach: (t<'v>, 'v => unit) => unit
  let forEachWithKey: (t<'v>, (key, 'v) => unit) => unit
  let reduce: (t<'v>, 'acc, ('acc, key, 'v) => 'acc) => 'acc
  let reduceRight: (t<'v>, 'acc, ('acc, key, 'v) => 'acc) => 'acc
  let some: (t<'v>, (key, 'v) => bool) => bool
  let every: (t<'v>, (key, 'v) => bool) => bool
  let find: (t<'v>, (key, 'v) => bool) => option<(key, 'v)>

  let unionWith: (t<'v>, t<'v>, ('v, 'v) => 'v) => t<'v>
  let merge: (t<'a>, t<'b>, (key, option<'a>, option<'b>) => option<'c>) => t<'c>
  let restrictKeys: (t<'v>, key => bool) => t<'v>
  let withoutKeys: (t<'v>, key => bool) => t<'v>

  let minEntry: t<'v> => option<(key, 'v)>
  let maxEntry: t<'v> => option<(key, 'v)>
  let popMin: t<'v> => option<((key, 'v), t<'v>)>
  let popMax: t<'v> => option<((key, 'v), t<'v>)>
  let split: (t<'v>, key) => (t<'v>, option<'v>, t<'v>)

  let keys: t<'v> => array<key>
  let values: t<'v> => array<'v>
  let entries: t<'v> => array<(key, 'v)>
  let equal: (t<'v>, t<'v>, ('v, 'v) => bool) => bool
}

module Tree = {
  type rec node<'k, 'v> = {
    mutable left: t<'k, 'v>,
    key: 'k,
    mutable value: 'v,
    mutable right: t<'k, 'v>,
    mutable height: int,
  }
  and t<'k, 'v> = option<node<'k, 'v>>

  let empty: t<'k, 'v> = None

  let height = (t: t<'k, 'v>): int =>
    switch t {
    | None => 0
    | Some(n) => n.height
    }

  let create = (left: t<'k, 'v>, key: 'k, value: 'v, right: t<'k, 'v>): t<'k, 'v> => {
    let hl = height(left)
    let hr = height(right)
    Some({left, key, value, right, height: (hl >= hr ? hl : hr) + 1})
  }

  let singleton = (key: 'k, value: 'v): t<'k, 'v> =>
    Some({left: None, key, value, right: None, height: 1})

  let bal = (l: t<'k, 'v>, k: 'k, v: 'v, r: t<'k, 'v>): t<'k, 'v> => {
    let hl = height(l)
    let hr = height(r)
    if hl > hr + 2 {
      switch l {
      | None => create(l, k, v, r)
      | Some(ln) =>
        let ll = ln.left
        let lr = ln.right
        if height(ll) >= height(lr) {
          create(ll, ln.key, ln.value, create(lr, k, v, r))
        } else {
          switch lr {
          | None => create(l, k, v, r)
          | Some(lrn) =>
            create(
              create(ll, ln.key, ln.value, lrn.left),
              lrn.key,
              lrn.value,
              create(lrn.right, k, v, r),
            )
          }
        }
      }
    } else if hr > hl + 2 {
      switch r {
      | None => create(l, k, v, r)
      | Some(rn) =>
        let rl = rn.left
        let rr = rn.right
        if height(rr) >= height(rl) {
          create(create(l, k, v, rl), rn.key, rn.value, rr)
        } else {
          switch rl {
          | None => create(l, k, v, r)
          | Some(rln) =>
            create(
              create(l, k, v, rln.left),
              rln.key,
              rln.value,
              create(rln.right, rn.key, rn.value, rr),
            )
          }
        }
      }
    } else {
      Some({left: l, key: k, value: v, right: r, height: (hl >= hr ? hl : hr) + 1})
    }
  }

  let rec addMinBinding = (t: t<'k, 'v>, k: 'k, v: 'v): t<'k, 'v> =>
    switch t {
    | None => singleton(k, v)
    | Some(n) => bal(addMinBinding(n.left, k, v), n.key, n.value, n.right)
    }

  let rec addMaxBinding = (t: t<'k, 'v>, k: 'k, v: 'v): t<'k, 'v> =>
    switch t {
    | None => singleton(k, v)
    | Some(n) => bal(n.left, n.key, n.value, addMaxBinding(n.right, k, v))
    }

  let rec join = (l: t<'k, 'v>, k: 'k, v: 'v, r: t<'k, 'v>): t<'k, 'v> =>
    switch (l, r) {
    | (None, _) => addMinBinding(r, k, v)
    | (_, None) => addMaxBinding(l, k, v)
    | (Some(ln), Some(rn)) =>
      if ln.height > rn.height + 2 {
        bal(ln.left, ln.key, ln.value, join(ln.right, k, v, r))
      } else if rn.height > ln.height + 2 {
        bal(join(l, k, v, rn.left), rn.key, rn.value, rn.right)
      } else {
        create(l, k, v, r)
      }
    }

  let rec popMinNode = (l: t<'k, 'v>, k: 'k, v: 'v, r: t<'k, 'v>): ('k, 'v, t<'k, 'v>) =>
    switch l {
    | None => (k, v, r)
    | Some(ln) =>
      let (mk, mv, l') = popMinNode(ln.left, ln.key, ln.value, ln.right)
      (mk, mv, bal(l', k, v, r))
    }

  let rec popMaxNode = (l: t<'k, 'v>, k: 'k, v: 'v, r: t<'k, 'v>): ('k, 'v, t<'k, 'v>) =>
    switch r {
    | None => (k, v, l)
    | Some(rn) =>
      let (mk, mv, r') = popMaxNode(rn.left, rn.key, rn.value, rn.right)
      (mk, mv, bal(l, k, v, r'))
    }

  let popMin = (t: t<'k, 'v>): option<(('k, 'v), t<'k, 'v>)> =>
    switch t {
    | None => None
    | Some(n) =>
      let (mk, mv, rest) = popMinNode(n.left, n.key, n.value, n.right)
      Some(((mk, mv), rest))
    }

  let popMax = (t: t<'k, 'v>): option<(('k, 'v), t<'k, 'v>)> =>
    switch t {
    | None => None
    | Some(n) =>
      let (mk, mv, rest) = popMaxNode(n.left, n.key, n.value, n.right)
      Some(((mk, mv), rest))
    }

  let mergeNodes = (t1: t<'k, 'v>, t2: t<'k, 'v>): t<'k, 'v> =>
    switch (t1, t2) {
    | (None, t) => t
    | (t, None) => t
    | (_, Some(n2)) =>
      let (mk, mv, r') = popMinNode(n2.left, n2.key, n2.value, n2.right)
      bal(t1, mk, mv, r')
    }

  let concat = (t1: t<'k, 'v>, t2: t<'k, 'v>): t<'k, 'v> =>
    switch (t1, t2) {
    | (None, t) => t
    | (t, None) => t
    | (_, Some(n2)) =>
      let (mk, mv, r') = popMinNode(n2.left, n2.key, n2.value, n2.right)
      join(t1, mk, mv, r')
    }

  let concatOrJoin = (t1: t<'k, 'v>, k: 'k, vOpt: option<'v>, t2: t<'k, 'v>): t<'k, 'v> =>
    switch vOpt {
    | Some(v) => join(t1, k, v, t2)
    | None => concat(t1, t2)
    }

  let isEmpty = (t: t<'k, 'v>): bool =>
    switch t {
    | None => true
    | Some(_) => false
    }

  let rec size = (t: t<'k, 'v>): int =>
    switch t {
    | None => 0
    | Some(n) => 1 + size(n.left) + size(n.right)
    }

  let rec get = (t: t<'k, 'v>, key: 'k, cmp: ('k, 'k) => Ordering.t): option<'v> =>
    switch t {
    | None => None
    | Some(n) =>
      let c = cmp(key, n.key)
      if c < Ordering.equal {
        get(n.left, key, cmp)
      } else if c > Ordering.equal {
        get(n.right, key, cmp)
      } else {
        Some(n.value)
      }
    }

  let rec getOr = (t: t<'k, 'v>, key: 'k, default: 'v, cmp: ('k, 'k) => Ordering.t): 'v =>
    switch t {
    | None => default
    | Some(n) =>
      let c = cmp(key, n.key)
      if c < Ordering.equal {
        getOr(n.left, key, default, cmp)
      } else if c > Ordering.equal {
        getOr(n.right, key, default, cmp)
      } else {
        n.value
      }
    }

  let rec has = (t: t<'k, 'v>, key: 'k, cmp: ('k, 'k) => Ordering.t): bool =>
    switch t {
    | None => false
    | Some(n) =>
      let c = cmp(key, n.key)
      if c < Ordering.equal {
        has(n.left, key, cmp)
      } else if c > Ordering.equal {
        has(n.right, key, cmp)
      } else {
        true
      }
    }

  let rec set = (t: t<'k, 'v>, key: 'k, value: 'v, cmp: ('k, 'k) => Ordering.t): t<'k, 'v> =>
    switch t {
    | None => singleton(key, value)
    | Some(n) =>
      let c = cmp(key, n.key)
      if c < Ordering.equal {
        let left = n.left
        let ll = set(left, key, value, cmp)
        if ll === left {
          t
        } else {
          bal(ll, n.key, n.value, n.right)
        }
      } else if c > Ordering.equal {
        let right = n.right
        let rr = set(right, key, value, cmp)
        if rr === right {
          t
        } else {
          bal(n.left, n.key, n.value, rr)
        }
      } else if n.value === value {
        t
      } else {
        Some({left: n.left, key, value, right: n.right, height: n.height})
      }
    }

  let rec delete = (t: t<'k, 'v>, key: 'k, cmp: ('k, 'k) => Ordering.t): t<'k, 'v> =>
    switch t {
    | None => None
    | Some(n) =>
      let c = cmp(key, n.key)
      if c < Ordering.equal {
        let left = n.left
        let ll = delete(left, key, cmp)
        if ll === left {
          t
        } else {
          bal(ll, n.key, n.value, n.right)
        }
      } else if c > Ordering.equal {
        let right = n.right
        let rr = delete(right, key, cmp)
        if rr === right {
          t
        } else {
          bal(n.left, n.key, n.value, rr)
        }
      } else {
        mergeNodes(n.left, n.right)
      }
    }

  let rec update = (
    t: t<'k, 'v>,
    key: 'k,
    f: option<'v> => option<'v>,
    cmp: ('k, 'k) => Ordering.t,
  ): t<'k, 'v> =>
    switch t {
    | None =>
      switch f(None) {
      | None => None
      | Some(v) => singleton(key, v)
      }
    | Some(n) =>
      let c = cmp(key, n.key)
      if c < Ordering.equal {
        let left = n.left
        let ll = update(left, key, f, cmp)
        if ll === left {
          t
        } else {
          bal(ll, n.key, n.value, n.right)
        }
      } else if c > Ordering.equal {
        let right = n.right
        let rr = update(right, key, f, cmp)
        if rr === right {
          t
        } else {
          bal(n.left, n.key, n.value, rr)
        }
      } else {
        switch f(Some(n.value)) {
        | None => mergeNodes(n.left, n.right)
        | Some(v') =>
          if v' === n.value {
            t
          } else {
            Some({left: n.left, key: n.key, value: v', right: n.right, height: n.height})
          }
        }
      }
    }

  let rec fromSortedArray = (arr: array<('k, 'v)>, lo: int, hi: int): t<'k, 'v> =>
    if lo > hi {
      None
    } else if lo == hi {
      let (k, v) = Array.getUnsafe(arr, lo)
      singleton(k, v)
    } else {
      let mid = lo + (hi - lo) / 2
      let (k, v) = Array.getUnsafe(arr, mid)
      let left = fromSortedArray(arr, lo, mid - 1)
      let right = fromSortedArray(arr, mid + 1, hi)
      create(left, k, v, right)
    }

  let rec fromSortedArrayRev = (arr: array<('k, 'v)>, lo: int, hi: int): t<'k, 'v> =>
    if lo > hi {
      None
    } else if lo == hi {
      let (k, v) = Array.getUnsafe(arr, lo)
      singleton(k, v)
    } else {
      let mid = lo + (hi - lo) / 2
      let (k, v) = Array.getUnsafe(arr, mid)
      let left = fromSortedArrayRev(arr, mid + 1, hi)
      let right = fromSortedArrayRev(arr, lo, mid - 1)
      create(left, k, v, right)
    }

  let calcHeight = (n: node<'k, 'v>): unit => {
    let hl = height(n.left)
    let hr = height(n.right)
    n.height = (hl >= hr ? hl : hr) + 1
  }

  let balMutate = (nt: node<'k, 'v>): node<'k, 'v> => {
    let l = nt.left
    let r = nt.right
    let hl = height(l)
    let hr = height(r)
    if hl > hr + 2 {
      switch l {
      | None => nt
      | Some(ln) =>
        let ll = ln.left
        let lr = ln.right
        if height(ll) >= height(lr) {
          nt.left = lr
          ln.right = Some(nt)
          calcHeight(nt)
          calcHeight(ln)
          ln
        } else {
          switch lr {
          | None => nt
          | Some(lrn) =>
            ln.right = lrn.left
            nt.left = lrn.right
            lrn.left = Some(ln)
            lrn.right = Some(nt)
            calcHeight(ln)
            calcHeight(nt)
            calcHeight(lrn)
            lrn
          }
        }
      }
    } else if hr > hl + 2 {
      switch r {
      | None => nt
      | Some(rn) =>
        let rl = rn.left
        let rr = rn.right
        if height(rr) >= height(rl) {
          nt.right = rl
          rn.left = Some(nt)
          calcHeight(nt)
          calcHeight(rn)
          rn
        } else {
          switch rl {
          | None => nt
          | Some(rln) =>
            nt.right = rln.left
            rn.left = rln.right
            rln.left = Some(nt)
            rln.right = Some(rn)
            calcHeight(nt)
            calcHeight(rn)
            calcHeight(rln)
            rln
          }
        }
      }
    } else {
      nt.height = (hl >= hr ? hl : hr) + 1
      nt
    }
  }

  let rec setMutate = (t: t<'k, 'v>, key: 'k, value: 'v, cmp: ('k, 'k) => Ordering.t): node<'k, 'v> =>
    switch t {
    | None => {left: None, key, value, right: None, height: 1}
    | Some(nt) =>
      let c = cmp(key, nt.key)
      if c < Ordering.equal {
        let ll = setMutate(nt.left, key, value, cmp)
        nt.left = Some(ll)
        balMutate(nt)
      } else if c > Ordering.equal {
        let rr = setMutate(nt.right, key, value, cmp)
        nt.right = Some(rr)
        balMutate(nt)
      } else {
        nt.value = value
        nt
      }
    }

  let rec setWithMutate = (
    t: t<'k, 'v>,
    key: 'k,
    value: 'v,
    combine: ('v, 'v) => 'v,
    cmp: ('k, 'k) => Ordering.t,
  ): node<'k, 'v> =>
    switch t {
    | None => {left: None, key, value, right: None, height: 1}
    | Some(nt) =>
      let c = cmp(key, nt.key)
      if c < Ordering.equal {
        let ll = setWithMutate(nt.left, key, value, combine, cmp)
        nt.left = Some(ll)
        balMutate(nt)
      } else if c > Ordering.equal {
        let rr = setWithMutate(nt.right, key, value, combine, cmp)
        nt.right = Some(rr)
        balMutate(nt)
      } else {
        nt.value = combine(nt.value, value)
        nt
      }
    }

  let rec strictlySortedLengthAsc = (
    arr: array<('k, 'v)>,
    i: int,
    lastIdx: int,
    cmp: ('k, 'k) => Ordering.t,
  ): int =>
    if i >= lastIdx {
      i + 1
    } else {
      let (k1, _) = Array.getUnsafe(arr, i)
      let (k2, _) = Array.getUnsafe(arr, i + 1)
      if cmp(k1, k2) < Ordering.equal {
        strictlySortedLengthAsc(arr, i + 1, lastIdx, cmp)
      } else {
        i + 1
      }
    }

  let rec strictlySortedLengthDesc = (
    arr: array<('k, 'v)>,
    i: int,
    lastIdx: int,
    cmp: ('k, 'k) => Ordering.t,
  ): int =>
    if i >= lastIdx {
      i + 1
    } else {
      let (k1, _) = Array.getUnsafe(arr, i)
      let (k2, _) = Array.getUnsafe(arr, i + 1)
      if cmp(k1, k2) > Ordering.equal {
        strictlySortedLengthDesc(arr, i + 1, lastIdx, cmp)
      } else {
        i + 1
      }
    }

  let buildPrefix = (arr: array<('k, 'v)>, len: int, cmp: ('k, 'k) => Ordering.t): (
    t<'k, 'v>,
    int,
  ) => {
    let (k0, _) = Array.getUnsafe(arr, 0)
    let (k1, _) = Array.getUnsafe(arr, 1)
    let c0 = cmp(k0, k1)
    if c0 < Ordering.equal {
      let prefixLen = strictlySortedLengthAsc(arr, 1, len - 1, cmp)
      (fromSortedArray(arr, 0, prefixLen - 1), prefixLen)
    } else if c0 > Ordering.equal {
      let prefixLen = strictlySortedLengthDesc(arr, 1, len - 1, cmp)
      (fromSortedArrayRev(arr, 0, prefixLen - 1), prefixLen)
    } else {
      let (k, v) = Array.getUnsafe(arr, 0)
      (singleton(k, v), 1)
    }
  }

  let fromArray = (arr: array<('k, 'v)>, cmp: ('k, 'k) => Ordering.t): t<'k, 'v> => {
    let len = Array.length(arr)
    if len == 0 {
      None
    } else if len == 1 {
      let (k, v) = Array.getUnsafe(arr, 0)
      singleton(k, v)
    } else {
      let (initTree, startIdx) = buildPrefix(arr, len, cmp)
      let rec loop = (i, acc) =>
        if i >= len {
          acc
        } else {
          let (k, v) = Array.getUnsafe(arr, i)
          loop(i + 1, Some(setMutate(acc, k, v, cmp)))
        }
      loop(startIdx, initTree)
    }
  }

  let fromArrayWith = (
    arr: array<('k, 'v)>,
    combine: ('v, 'v) => 'v,
    cmp: ('k, 'k) => Ordering.t,
  ): t<'k, 'v> => {
    let len = Array.length(arr)
    if len == 0 {
      None
    } else if len == 1 {
      let (k, v) = Array.getUnsafe(arr, 0)
      singleton(k, v)
    } else {
      let (initTree, startIdx) = buildPrefix(arr, len, cmp)
      let rec loop = (i, acc) =>
        if i >= len {
          acc
        } else {
          let (k, v) = Array.getUnsafe(arr, i)
          loop(i + 1, Some(setWithMutate(acc, k, v, combine, cmp)))
        }
      loop(startIdx, initTree)
    }
  }

  let rec fillEntries = (t: t<'k, 'v>, acc: array<('k, 'v)>): unit =>
    switch t {
    | None => ()
    | Some(n) =>
      fillEntries(n.left, acc)
      Array.push(acc, (n.key, n.value))
      fillEntries(n.right, acc)
    }

  let toArray = (t: t<'k, 'v>): array<('k, 'v)> => {
    let acc = []
    fillEntries(t, acc)
    acc
  }

  let entries = toArray

  let fromList = (xs: list<('k, 'v)>, cmp: ('k, 'k) => Ordering.t): t<'k, 'v> =>
    fromArray(List.toArray(xs), cmp)

  let rec toListAux = (t: t<'k, 'v>, acc: list<('k, 'v)>): list<('k, 'v)> =>
    switch t {
    | None => acc
    | Some(n) => toListAux(n.left, list{(n.key, n.value), ...toListAux(n.right, acc)})
    }

  let toList = (t: t<'k, 'v>): list<('k, 'v)> => toListAux(t, list{})

  let rec fillKeys = (t: t<'k, 'v>, acc: array<'k>): unit =>
    switch t {
    | None => ()
    | Some(n) =>
      fillKeys(n.left, acc)
      Array.push(acc, n.key)
      fillKeys(n.right, acc)
    }

  let keys = (t: t<'k, 'v>): array<'k> => {
    let acc = []
    fillKeys(t, acc)
    acc
  }

  let rec fillValues = (t: t<'k, 'v>, acc: array<'v>): unit =>
    switch t {
    | None => ()
    | Some(n) =>
      fillValues(n.left, acc)
      Array.push(acc, n.value)
      fillValues(n.right, acc)
    }

  let values = (t: t<'k, 'v>): array<'v> => {
    let acc = []
    fillValues(t, acc)
    acc
  }

  let rec map = (t: t<'k, 'a>, f: 'a => 'b): t<'k, 'b> =>
    switch t {
    | None => None
    | Some(n) =>
      let l' = map(n.left, f)
      let v' = f(n.value)
      let r' = map(n.right, f)
      Some({left: l', key: n.key, value: v', right: r', height: n.height})
    }

  let rec mapWithKey = (t: t<'k, 'a>, f: ('k, 'a) => 'b): t<'k, 'b> =>
    switch t {
    | None => None
    | Some(n) =>
      let l' = mapWithKey(n.left, f)
      let v' = f(n.key, n.value)
      let r' = mapWithKey(n.right, f)
      Some({left: l', key: n.key, value: v', right: r', height: n.height})
    }

  let rec filter = (t: t<'k, 'v>, pred: 'v => bool): t<'k, 'v> =>
    switch t {
    | None => None
    | Some(n) =>
      let left = n.left
      let right = n.right
      let l' = filter(left, pred)
      let keep = pred(n.value)
      let r' = filter(right, pred)
      if keep {
        if l' === left && r' === right {
          t
        } else {
          join(l', n.key, n.value, r')
        }
      } else {
        concat(l', r')
      }
    }

  let rec filterWithKey = (t: t<'k, 'v>, pred: ('k, 'v) => bool): t<'k, 'v> =>
    switch t {
    | None => None
    | Some(n) =>
      let left = n.left
      let right = n.right
      let l' = filterWithKey(left, pred)
      let keep = pred(n.key, n.value)
      let r' = filterWithKey(right, pred)
      if keep {
        if l' === left && r' === right {
          t
        } else {
          join(l', n.key, n.value, r')
        }
      } else {
        concat(l', r')
      }
    }

  let rec filterMap = (t: t<'k, 'a>, f: 'a => option<'b>): t<'k, 'b> =>
    switch t {
    | None => None
    | Some(n) =>
      let l' = filterMap(n.left, f)
      let vOpt = f(n.value)
      let r' = filterMap(n.right, f)
      concatOrJoin(l', n.key, vOpt, r')
    }

  let rec filterMapWithKey = (t: t<'k, 'a>, f: ('k, 'a) => option<'b>): t<'k, 'b> =>
    switch t {
    | None => None
    | Some(n) =>
      let l' = filterMapWithKey(n.left, f)
      let vOpt = f(n.key, n.value)
      let r' = filterMapWithKey(n.right, f)
      concatOrJoin(l', n.key, vOpt, r')
    }

  let rec partition = (t: t<'k, 'v>, pred: ('k, 'v) => bool): (t<'k, 'v>, t<'k, 'v>) =>
    switch t {
    | None => (None, None)
    | Some(n) =>
      let (lt, lf) = partition(n.left, pred)
      let keep = pred(n.key, n.value)
      let (rt, rf) = partition(n.right, pred)
      if keep {
        (join(lt, n.key, n.value, rt), concat(lf, rf))
      } else {
        (concat(lt, rt), join(lf, n.key, n.value, rf))
      }
    }

  let rec forEach = (t: t<'k, 'v>, f: 'v => unit): unit =>
    switch t {
    | None => ()
    | Some(n) =>
      forEach(n.left, f)
      f(n.value)
      forEach(n.right, f)
    }

  let rec forEachWithKey = (t: t<'k, 'v>, f: ('k, 'v) => unit): unit =>
    switch t {
    | None => ()
    | Some(n) =>
      forEachWithKey(n.left, f)
      f(n.key, n.value)
      forEachWithKey(n.right, f)
    }

  let rec reduce = (t: t<'k, 'v>, acc: 'acc, f: ('acc, 'k, 'v) => 'acc): 'acc =>
    switch t {
    | None => acc
    | Some(n) =>
      let acc = reduce(n.left, acc, f)
      let acc = f(acc, n.key, n.value)
      reduce(n.right, acc, f)
    }

  let rec reduceRight = (t: t<'k, 'v>, acc: 'acc, f: ('acc, 'k, 'v) => 'acc): 'acc =>
    switch t {
    | None => acc
    | Some(n) =>
      let acc = reduceRight(n.right, acc, f)
      let acc = f(acc, n.key, n.value)
      reduceRight(n.left, acc, f)
    }

  let rec some = (t: t<'k, 'v>, pred: ('k, 'v) => bool): bool =>
    switch t {
    | None => false
    | Some(n) => some(n.left, pred) || pred(n.key, n.value) || some(n.right, pred)
    }

  let rec every = (t: t<'k, 'v>, pred: ('k, 'v) => bool): bool =>
    switch t {
    | None => true
    | Some(n) => every(n.left, pred) && pred(n.key, n.value) && every(n.right, pred)
    }

  let rec find = (t: t<'k, 'v>, pred: ('k, 'v) => bool): option<('k, 'v)> =>
    switch t {
    | None => None
    | Some(n) =>
      switch find(n.left, pred) {
      | Some(_) as found => found
      | None =>
        if pred(n.key, n.value) {
          Some((n.key, n.value))
        } else {
          find(n.right, pred)
        }
      }
    }

  let rec splitAux = (
    t: t<'k, 'v>,
    key: 'k,
    pres: ref<option<'v>>,
    cmp: ('k, 'k) => Ordering.t,
  ): (t<'k, 'v>, t<'k, 'v>) =>
    switch t {
    | None => (None, None)
    | Some(n) =>
      let c = cmp(key, n.key)
      if c < Ordering.equal {
        let (ll, rl) = splitAux(n.left, key, pres, cmp)
        (ll, join(rl, n.key, n.value, n.right))
      } else if c > Ordering.equal {
        let (lr, rr) = splitAux(n.right, key, pres, cmp)
        (join(n.left, n.key, n.value, lr), rr)
      } else {
        pres.contents = Some(n.value)
        (n.left, n.right)
      }
    }

  let split = (t: t<'k, 'v>, key: 'k, cmp: ('k, 'k) => Ordering.t): (
    t<'k, 'v>,
    option<'v>,
    t<'k, 'v>,
  ) => {
    let pres = ref(None)
    let (l, r) = splitAux(t, key, pres, cmp)
    (l, pres.contents, r)
  }

  let rec unionWith = (
    t1: t<'k, 'v>,
    t2: t<'k, 'v>,
    combine: ('v, 'v) => 'v,
    cmp: ('k, 'k) => Ordering.t,
  ): t<'k, 'v> =>
    switch (t1, t2) {
    | (None, t) => t
    | (t, None) => t
    | (Some(n1), Some(n2)) =>
      if n1.height >= n2.height {
        let pres = ref(None)
        let (l2', r2') = splitAux(t2, n1.key, pres, cmp)
        let l = unionWith(n1.left, l2', combine, cmp)
        let r = unionWith(n1.right, r2', combine, cmp)
        let v = switch pres.contents {
        | None => n1.value
        | Some(v2') => combine(n1.value, v2')
        }
        join(l, n1.key, v, r)
      } else {
        let pres = ref(None)
        let (l1', r1') = splitAux(t1, n2.key, pres, cmp)
        let l = unionWith(l1', n2.left, combine, cmp)
        let r = unionWith(r1', n2.right, combine, cmp)
        let v = switch pres.contents {
        | None => n2.value
        | Some(v1') => combine(v1', n2.value)
        }
        join(l, n2.key, v, r)
      }
    }

  let rec merge = (
    t1: t<'k, 'a>,
    t2: t<'k, 'b>,
    f: ('k, option<'a>, option<'b>) => option<'c>,
    cmp: ('k, 'k) => Ordering.t,
  ): t<'k, 'c> =>
    switch (t1, t2) {
    | (None, None) => None
    | (Some(n1), _) if n1.height >= height(t2) =>
      let pres = ref(None)
      let (l2, r2) = splitAux(t2, n1.key, pres, cmp)
      let l = merge(n1.left, l2, f, cmp)
      let vOpt = f(n1.key, Some(n1.value), pres.contents)
      let r = merge(n1.right, r2, f, cmp)
      concatOrJoin(l, n1.key, vOpt, r)
    | (_, Some(n2)) =>
      let pres = ref(None)
      let (l1, r1) = splitAux(t1, n2.key, pres, cmp)
      let l = merge(l1, n2.left, f, cmp)
      let vOpt = f(n2.key, pres.contents, Some(n2.value))
      let r = merge(r1, n2.right, f, cmp)
      concatOrJoin(l, n2.key, vOpt, r)
    | (_, None) => None
    }

  let restrictKeys = (t: t<'k, 'v>, pred: 'k => bool): t<'k, 'v> =>
    filterWithKey(t, (k, _) => pred(k))

  let withoutKeys = (t: t<'k, 'v>, pred: 'k => bool): t<'k, 'v> =>
    filterWithKey(t, (k, _) => !pred(k))

  let rec minEntry = (t: t<'k, 'v>): option<('k, 'v)> =>
    switch t {
    | None => None
    | Some({left: None, key, value}) => Some((key, value))
    | Some({left}) => minEntry(left)
    }

  let rec maxEntry = (t: t<'k, 'v>): option<('k, 'v)> =>
    switch t {
    | None => None
    | Some({key, value, right: None}) => Some((key, value))
    | Some({right}) => maxEntry(right)
    }

  type rec enum<'k, 'v> =
    | End
    | More('k, 'v, t<'k, 'v>, enum<'k, 'v>)

  let rec consEnum = (t: t<'k, 'v>, e: enum<'k, 'v>): enum<'k, 'v> =>
    switch t {
    | None => e
    | Some(n) => consEnum(n.left, More(n.key, n.value, n.right, e))
    }

  let rec equalAux = (
    e1: enum<'k, 'v>,
    e2: enum<'k, 'v>,
    eqVal: ('v, 'v) => bool,
    cmp: ('k, 'k) => Ordering.t,
  ): bool =>
    switch (e1, e2) {
    | (End, End) => true
    | (End, _) | (_, End) => false
    | (More(k1, v1, r1, e1'), More(k2, v2, r2, e2')) =>
      cmp(k1, k2) == Ordering.equal &&
      eqVal(v1, v2) &&
      equalAux(consEnum(r1, e1'), consEnum(r2, e2'), eqVal, cmp)
    }

  let equal = (
    t1: t<'k, 'v>,
    t2: t<'k, 'v>,
    eqVal: ('v, 'v) => bool,
    cmp: ('k, 'k) => Ordering.t,
  ): bool => equalAux(consEnum(t1, End), consEnum(t2, End), eqVal, cmp)
}

module type SImpl = {
  type key
  type t<'v> = Tree.t<key, 'v>

  let empty: t<'v>
  let singleton: (key, 'v) => t<'v>
  let fromArray: array<(key, 'v)> => t<'v>
  let fromArrayWith: (array<(key, 'v)>, ('v, 'v) => 'v) => t<'v>
  let toArray: t<'v> => array<(key, 'v)>
  let fromList: list<(key, 'v)> => t<'v>
  let toList: t<'v> => list<(key, 'v)>

  let size: t<'v> => int
  let isEmpty: t<'v> => bool
  let get: (t<'v>, key) => option<'v>
  let getOr: (t<'v>, key, 'v) => 'v
  let has: (t<'v>, key) => bool
  let set: (t<'v>, key, 'v) => t<'v>
  let delete: (t<'v>, key) => t<'v>
  let update: (t<'v>, key, option<'v> => option<'v>) => t<'v>

  let map: (t<'a>, 'a => 'b) => t<'b>
  let mapWithKey: (t<'a>, (key, 'a) => 'b) => t<'b>
  let filter: (t<'v>, 'v => bool) => t<'v>
  let filterWithKey: (t<'v>, (key, 'v) => bool) => t<'v>
  let filterMap: (t<'a>, 'a => option<'b>) => t<'b>
  let filterMapWithKey: (t<'a>, (key, 'a) => option<'b>) => t<'b>
  let partition: (t<'v>, (key, 'v) => bool) => (t<'v>, t<'v>)

  let forEach: (t<'v>, 'v => unit) => unit
  let forEachWithKey: (t<'v>, (key, 'v) => unit) => unit
  let reduce: (t<'v>, 'acc, ('acc, key, 'v) => 'acc) => 'acc
  let reduceRight: (t<'v>, 'acc, ('acc, key, 'v) => 'acc) => 'acc
  let some: (t<'v>, (key, 'v) => bool) => bool
  let every: (t<'v>, (key, 'v) => bool) => bool
  let find: (t<'v>, (key, 'v) => bool) => option<(key, 'v)>

  let unionWith: (t<'v>, t<'v>, ('v, 'v) => 'v) => t<'v>
  let merge: (t<'a>, t<'b>, (key, option<'a>, option<'b>) => option<'c>) => t<'c>
  let restrictKeys: (t<'v>, key => bool) => t<'v>
  let withoutKeys: (t<'v>, key => bool) => t<'v>

  let minEntry: t<'v> => option<(key, 'v)>
  let maxEntry: t<'v> => option<(key, 'v)>
  let popMin: t<'v> => option<((key, 'v), t<'v>)>
  let popMax: t<'v> => option<((key, 'v), t<'v>)>
  let split: (t<'v>, key) => (t<'v>, option<'v>, t<'v>)

  let keys: t<'v> => array<key>
  let values: t<'v> => array<'v>
  let entries: t<'v> => array<(key, 'v)>
  let equal: (t<'v>, t<'v>, ('v, 'v) => bool) => bool
}

let makeWithOrd = (type k, ~cmp: (k, k) => Ordering.t): module(SImpl with type key = k) => {
  module M = {
    type key = k
    type t<'v> = Tree.t<key, 'v>

    let empty = Tree.empty
    let singleton = Tree.singleton
    let fromArray = arr => Tree.fromArray(arr, cmp)
    let fromArrayWith = (arr, combine) => Tree.fromArrayWith(arr, combine, cmp)
    let toArray = Tree.toArray
    let fromList = xs => Tree.fromList(xs, cmp)
    let toList = Tree.toList

    let size = Tree.size
    let isEmpty = Tree.isEmpty
    let get = (t, k) => Tree.get(t, k, cmp)
    let getOr = (t, k, default) => Tree.getOr(t, k, default, cmp)
    let has = (t, k) => Tree.has(t, k, cmp)
    let set = (t, k, v) => Tree.set(t, k, v, cmp)
    let delete = (t, k) => Tree.delete(t, k, cmp)
    let update = (t, k, f) => Tree.update(t, k, f, cmp)

    let map = Tree.map
    let mapWithKey = Tree.mapWithKey
    let filter = Tree.filter
    let filterWithKey = Tree.filterWithKey
    let filterMap = Tree.filterMap
    let filterMapWithKey = Tree.filterMapWithKey
    let partition = Tree.partition

    let forEach = Tree.forEach
    let forEachWithKey = Tree.forEachWithKey
    let reduce = Tree.reduce
    let reduceRight = Tree.reduceRight
    let some = Tree.some
    let every = Tree.every
    let find = Tree.find

    let unionWith = (t1, t2, combine) => Tree.unionWith(t1, t2, combine, cmp)
    let merge = (t1, t2, f) => Tree.merge(t1, t2, f, cmp)
    let restrictKeys = Tree.restrictKeys
    let withoutKeys = Tree.withoutKeys

    let minEntry = Tree.minEntry
    let maxEntry = Tree.maxEntry
    let popMin = Tree.popMin
    let popMax = Tree.popMax
    let split = (t, k) => Tree.split(t, k, cmp)

    let keys = Tree.keys
    let values = Tree.values
    let entries = Tree.entries
    let equal = (t1, t2, eqVal) => Tree.equal(t1, t2, eqVal, cmp)
  }
  module(M)
}

module Make = (Key: Ord): (S with type key = Key.t) => {
  include unpack(makeWithOrd(~cmp=Key.compare): SImpl with type key = Key.t)
}

module IntOrd: Ord with type t = int = {
  type t = int
  let compare = Int.compare
}

module StringOrd: Ord with type t = string = {
  type t = string
  let compare = String.compare
}

module FloatOrd: Ord with type t = float = {
  type t = float
  let compare = (a, b) => {
    let aNaN = Float.isNaN(a)
    let bNaN = Float.isNaN(b)
    if aNaN && bNaN {
      Ordering.equal
    } else if aNaN {
      Ordering.less
    } else if bNaN {
      Ordering.greater
    } else {
      Float.compare(a, b)
    }
  }
}

module BigIntOrd: Ord with type t = BigInt.t = {
  type t = BigInt.t
  let compare = Stdlib__BigInt_Ext.compare
}

module MakeTuple2Ord = (A: Ord, B: Ord): (Ord with type t = (A.t, B.t)) => {
  type t = (A.t, B.t)
  let compare = ((a1, b1), (a2, b2)) => {
    let c = A.compare(a1, a2)
    Ordering.isEqual(c) ? B.compare(b1, b2) : c
  }
}

module MakeTuple3Ord = (A: Ord, B: Ord, C: Ord): (Ord with type t = (A.t, B.t, C.t)) => {
  type t = (A.t, B.t, C.t)
  let compare = ((a1, b1, c1), (a2, b2, c2)) => {
    let ca = A.compare(a1, a2)
    if !Ordering.isEqual(ca) {
      ca
    } else {
      let cb = B.compare(b1, b2)
      Ordering.isEqual(cb) ? C.compare(c1, c2) : cb
    }
  }
}

module Key = {
  module Int = Make(IntOrd)
  module String = Make(StringOrd)
  module Float = Make(FloatOrd)
  module BigInt = Make(BigIntOrd)

  module Tuple2 = {
    module Make = (A: Ord, B: Ord) => Make(MakeTuple2Ord(A, B))

    module IntInt = Make(IntOrd, IntOrd)
    module IntString = Make(IntOrd, StringOrd)
    module StringInt = Make(StringOrd, IntOrd)
    module FloatFloat = Make(FloatOrd, FloatOrd)
  }

  module Tuple3 = {
    module Make = (A: Ord, B: Ord, C: Ord) => Make(MakeTuple3Ord(A, B, C))

    module IntIntInt = Make(IntOrd, IntOrd, IntOrd)
    module FloatFloatFloat = Make(FloatOrd, FloatOrd, FloatOrd)
  }
}
