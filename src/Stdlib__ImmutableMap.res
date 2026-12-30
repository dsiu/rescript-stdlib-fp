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
  type rec t<'k, 'v> =
    | Empty
    | Node({left: t<'k, 'v>, key: 'k, value: 'v, right: t<'k, 'v>, height: int})

  let empty = Empty

  let height = t =>
    switch t {
    | Empty => 0
    | Node({height}) => height
    }

  let create = (left, key, value, right) => {
    let hl = height(left)
    let hr = height(right)
    Node({left, key, value, right, height: (hl >= hr ? hl : hr) + 1})
  }

  let singleton = (key, value) => Node({left: Empty, key, value, right: Empty, height: 1})

  let bal = (l, k, v, r) => {
    let hl = height(l)
    let hr = height(r)
    if hl > hr + 2 {
      switch l {
      | Empty => create(l, k, v, r)
      | Node({left: ll, key: lk, value: lv, right: lr}) =>
        if height(ll) >= height(lr) {
          create(ll, lk, lv, create(lr, k, v, r))
        } else {
          switch lr {
          | Empty => create(l, k, v, r)
          | Node({left: lrl, key: lrk, value: lrv, right: lrr}) =>
            create(create(ll, lk, lv, lrl), lrk, lrv, create(lrr, k, v, r))
          }
        }
      }
    } else if hr > hl + 2 {
      switch r {
      | Empty => create(l, k, v, r)
      | Node({left: rl, key: rk, value: rv, right: rr}) =>
        if height(rr) >= height(rl) {
          create(create(l, k, v, rl), rk, rv, rr)
        } else {
          switch rl {
          | Empty => create(l, k, v, r)
          | Node({left: rll, key: rlk, value: rlv, right: rlr}) =>
            create(create(l, k, v, rll), rlk, rlv, create(rlr, rk, rv, rr))
          }
        }
      }
    } else {
      Node({left: l, key: k, value: v, right: r, height: (hl >= hr ? hl : hr) + 1})
    }
  }

  let rec addMinBinding = (t, k, v) =>
    switch t {
    | Empty => singleton(k, v)
    | Node({left, key, value, right}) => bal(addMinBinding(left, k, v), key, value, right)
    }

  let rec addMaxBinding = (t, k, v) =>
    switch t {
    | Empty => singleton(k, v)
    | Node({left, key, value, right}) => bal(left, key, value, addMaxBinding(right, k, v))
    }

  let rec join = (l, k, v, r) =>
    switch (l, r) {
    | (Empty, _) => addMinBinding(r, k, v)
    | (_, Empty) => addMaxBinding(l, k, v)
    | (
        Node({left: ll, key: lk, value: lv, right: lr, height: lh}),
        Node({left: rl, key: rk, value: rv, right: rr, height: rh}),
      ) =>
      if lh > rh + 2 {
        bal(ll, lk, lv, join(lr, k, v, r))
      } else if rh > lh + 2 {
        bal(join(l, k, v, rl), rk, rv, rr)
      } else {
        create(l, k, v, r)
      }
    }

  let rec popMinNode = (l, k, v, r) =>
    switch l {
    | Empty => (k, v, r)
    | Node({left: ll, key: lk, value: lv, right: lr}) =>
      let (mk, mv, l') = popMinNode(ll, lk, lv, lr)
      (mk, mv, bal(l', k, v, r))
    }

  let rec popMaxNode = (l, k, v, r) =>
    switch r {
    | Empty => (k, v, l)
    | Node({left: rl, key: rk, value: rv, right: rr}) =>
      let (mk, mv, r') = popMaxNode(rl, rk, rv, rr)
      (mk, mv, bal(l, k, v, r'))
    }

  let popMin = t =>
    switch t {
    | Empty => None
    | Node({left, key, value, right}) =>
      let (mk, mv, rest) = popMinNode(left, key, value, right)
      Some(((mk, mv), rest))
    }

  let popMax = t =>
    switch t {
    | Empty => None
    | Node({left, key, value, right}) =>
      let (mk, mv, rest) = popMaxNode(left, key, value, right)
      Some(((mk, mv), rest))
    }

  let mergeNodes = (t1, t2) =>
    switch (t1, t2) {
    | (Empty, t) => t
    | (t, Empty) => t
    | (_, Node({left, key, value, right})) =>
      let (mk, mv, r') = popMinNode(left, key, value, right)
      bal(t1, mk, mv, r')
    }

  let concat = (t1, t2) =>
    switch (t1, t2) {
    | (Empty, t) => t
    | (t, Empty) => t
    | (_, Node({left, key, value, right})) =>
      let (mk, mv, r') = popMinNode(left, key, value, right)
      join(t1, mk, mv, r')
    }

  let concatOrJoin = (t1, k, vOpt, t2) =>
    switch vOpt {
    | Some(v) => join(t1, k, v, t2)
    | None => concat(t1, t2)
    }

  let isEmpty = t =>
    switch t {
    | Empty => true
    | Node(_) => false
    }

  let rec size = t =>
    switch t {
    | Empty => 0
    | Node({left, right}) => 1 + size(left) + size(right)
    }

  let rec get = (t, key, cmp) =>
    switch t {
    | Empty => None
    | Node({left, key: k, value, right}) =>
      let c = cmp(key, k)
      if Ordering.isLess(c) {
        get(left, key, cmp)
      } else if Ordering.isGreater(c) {
        get(right, key, cmp)
      } else {
        Some(value)
      }
    }

  let rec getOr = (t, key, default, cmp) =>
    switch t {
    | Empty => default
    | Node({left, key: k, value, right}) =>
      let c = cmp(key, k)
      if Ordering.isLess(c) {
        getOr(left, key, default, cmp)
      } else if Ordering.isGreater(c) {
        getOr(right, key, default, cmp)
      } else {
        value
      }
    }

  let rec has = (t, key, cmp) =>
    switch t {
    | Empty => false
    | Node({left, key: k, right}) =>
      let c = cmp(key, k)
      if Ordering.isLess(c) {
        has(left, key, cmp)
      } else if Ordering.isGreater(c) {
        has(right, key, cmp)
      } else {
        true
      }
    }

  let rec set = (t, key, value, cmp) =>
    switch t {
    | Empty => singleton(key, value)
    | Node({left, key: k, value: v, right, height}) =>
      let c = cmp(key, k)
      if Ordering.isLess(c) {
        let ll = set(left, key, value, cmp)
        if ll === left {
          t
        } else {
          bal(ll, k, v, right)
        }
      } else if Ordering.isGreater(c) {
        let rr = set(right, key, value, cmp)
        if rr === right {
          t
        } else {
          bal(left, k, v, rr)
        }
      } else if v === value {
        t
      } else {
        Node({left, key, value, right, height})
      }
    }

  let rec delete = (t, key, cmp) =>
    switch t {
    | Empty => Empty
    | Node({left, key: k, value: v, right}) =>
      let c = cmp(key, k)
      if Ordering.isLess(c) {
        let ll = delete(left, key, cmp)
        if ll === left {
          t
        } else {
          bal(ll, k, v, right)
        }
      } else if Ordering.isGreater(c) {
        let rr = delete(right, key, cmp)
        if rr === right {
          t
        } else {
          bal(left, k, v, rr)
        }
      } else {
        mergeNodes(left, right)
      }
    }

  let rec update = (t, key, f, cmp) =>
    switch t {
    | Empty =>
      switch f(None) {
      | None => Empty
      | Some(v) => singleton(key, v)
      }
    | Node({left, key: k, value: v, right, height}) =>
      let c = cmp(key, k)
      if Ordering.isLess(c) {
        let ll = update(left, key, f, cmp)
        if ll === left {
          t
        } else {
          bal(ll, k, v, right)
        }
      } else if Ordering.isGreater(c) {
        let rr = update(right, key, f, cmp)
        if rr === right {
          t
        } else {
          bal(left, k, v, rr)
        }
      } else {
        switch f(Some(v)) {
        | None => mergeNodes(left, right)
        | Some(v') =>
          if v' === v {
            t
          } else {
            Node({left, key: k, value: v', right, height})
          }
        }
      }
    }

  let rec fromSortedArray = (arr, lo, hi) =>
    if lo > hi {
      Empty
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

  let fromArray = (arr, cmp) => {
    let len = Array.length(arr)
    if len == 0 {
      Empty
    } else if len == 1 {
      let (k, v) = Array.getUnsafe(arr, 0)
      singleton(k, v)
    } else {
      let indexed = Array.mapWithIndex(arr, ((k, v), i) => (k, v, i))
      Array.sort(indexed, ((k1, _, i1), (k2, _, i2)) => {
        let c = cmp(k1, k2)
        Ordering.isEqual(c) ? Int.compare(i1, i2) : c
      })
      let deduped = []
      for i in 0 to len - 1 {
        let (k, v, _) = Array.getUnsafe(indexed, i)
        let isLastForKey = if i == len - 1 {
          true
        } else {
          let (nextK, _, _) = Array.getUnsafe(indexed, i + 1)
          !Ordering.isEqual(cmp(k, nextK))
        }
        if isLastForKey {
          Array.push(deduped, (k, v))
        }
      }
      fromSortedArray(deduped, 0, Array.length(deduped) - 1)
    }
  }

  let fromArrayWith = (arr, combine, cmp) => {
    let len = Array.length(arr)
    if len == 0 {
      Empty
    } else if len == 1 {
      let (k, v) = Array.getUnsafe(arr, 0)
      singleton(k, v)
    } else {
      let indexed = Array.mapWithIndex(arr, ((k, v), i) => (k, v, i))
      Array.sort(indexed, ((k1, _, i1), (k2, _, i2)) => {
        let c = cmp(k1, k2)
        Ordering.isEqual(c) ? Int.compare(i1, i2) : c
      })
      let deduped = []
      let (firstK, firstV, _) = Array.getUnsafe(indexed, 0)
      let rec loop = (i, curK, curV) =>
        if i >= len {
          Array.push(deduped, (curK, curV))
        } else {
          let (k, v, _) = Array.getUnsafe(indexed, i)
          if Ordering.isEqual(cmp(curK, k)) {
            loop(i + 1, curK, combine(curV, v))
          } else {
            Array.push(deduped, (curK, curV))
            loop(i + 1, k, v)
          }
        }
      loop(1, firstK, firstV)
      fromSortedArray(deduped, 0, Array.length(deduped) - 1)
    }
  }

  let rec fillEntries = (t, acc) =>
    switch t {
    | Empty => ()
    | Node({left, key, value, right}) =>
      fillEntries(left, acc)
      Array.push(acc, (key, value))
      fillEntries(right, acc)
    }

  let toArray = t => {
    let acc = []
    fillEntries(t, acc)
    acc
  }

  let entries = toArray

  let fromList = (xs, cmp) => fromArray(List.toArray(xs), cmp)

  let rec toListAux = (t, acc) =>
    switch t {
    | Empty => acc
    | Node({left, key, value, right}) =>
      toListAux(left, list{(key, value), ...toListAux(right, acc)})
    }

  let toList = t => toListAux(t, list{})

  let rec fillKeys = (t, acc) =>
    switch t {
    | Empty => ()
    | Node({left, key, right}) =>
      fillKeys(left, acc)
      Array.push(acc, key)
      fillKeys(right, acc)
    }

  let keys = t => {
    let acc = []
    fillKeys(t, acc)
    acc
  }

  let rec fillValues = (t, acc) =>
    switch t {
    | Empty => ()
    | Node({left, value, right}) =>
      fillValues(left, acc)
      Array.push(acc, value)
      fillValues(right, acc)
    }

  let values = t => {
    let acc = []
    fillValues(t, acc)
    acc
  }

  let rec map = (t, f) =>
    switch t {
    | Empty => Empty
    | Node({left, key, value, right, height}) =>
      let l' = map(left, f)
      let v' = f(value)
      let r' = map(right, f)
      Node({left: l', key, value: v', right: r', height})
    }

  let rec mapWithKey = (t, f) =>
    switch t {
    | Empty => Empty
    | Node({left, key, value, right, height}) =>
      let l' = mapWithKey(left, f)
      let v' = f(key, value)
      let r' = mapWithKey(right, f)
      Node({left: l', key, value: v', right: r', height})
    }

  let rec filter = (t, pred) =>
    switch t {
    | Empty => Empty
    | Node({left, key, value, right}) =>
      let l' = filter(left, pred)
      let keep = pred(value)
      let r' = filter(right, pred)
      if keep {
        if l' === left && r' === right {
          t
        } else {
          join(l', key, value, r')
        }
      } else {
        concat(l', r')
      }
    }

  let rec filterWithKey = (t, pred) =>
    switch t {
    | Empty => Empty
    | Node({left, key, value, right}) =>
      let l' = filterWithKey(left, pred)
      let keep = pred(key, value)
      let r' = filterWithKey(right, pred)
      if keep {
        if l' === left && r' === right {
          t
        } else {
          join(l', key, value, r')
        }
      } else {
        concat(l', r')
      }
    }

  let rec filterMap = (t, f) =>
    switch t {
    | Empty => Empty
    | Node({left, key, value, right}) =>
      let l' = filterMap(left, f)
      let vOpt = f(value)
      let r' = filterMap(right, f)
      concatOrJoin(l', key, vOpt, r')
    }

  let rec filterMapWithKey = (t, f) =>
    switch t {
    | Empty => Empty
    | Node({left, key, value, right}) =>
      let l' = filterMapWithKey(left, f)
      let vOpt = f(key, value)
      let r' = filterMapWithKey(right, f)
      concatOrJoin(l', key, vOpt, r')
    }

  let rec partition = (t, pred) =>
    switch t {
    | Empty => (Empty, Empty)
    | Node({left, key, value, right}) =>
      let (lt, lf) = partition(left, pred)
      let keep = pred(key, value)
      let (rt, rf) = partition(right, pred)
      if keep {
        (join(lt, key, value, rt), concat(lf, rf))
      } else {
        (concat(lt, rt), join(lf, key, value, rf))
      }
    }

  let rec forEach = (t, f) =>
    switch t {
    | Empty => ()
    | Node({left, value, right}) =>
      forEach(left, f)
      f(value)
      forEach(right, f)
    }

  let rec forEachWithKey = (t, f) =>
    switch t {
    | Empty => ()
    | Node({left, key, value, right}) =>
      forEachWithKey(left, f)
      f(key, value)
      forEachWithKey(right, f)
    }

  let rec reduce = (t, acc, f) =>
    switch t {
    | Empty => acc
    | Node({left, key, value, right}) =>
      let acc = reduce(left, acc, f)
      let acc = f(acc, key, value)
      reduce(right, acc, f)
    }

  let rec reduceRight = (t, acc, f) =>
    switch t {
    | Empty => acc
    | Node({left, key, value, right}) =>
      let acc = reduceRight(right, acc, f)
      let acc = f(acc, key, value)
      reduceRight(left, acc, f)
    }

  let rec some = (t, pred) =>
    switch t {
    | Empty => false
    | Node({left, key, value, right}) =>
      some(left, pred) || pred(key, value) || some(right, pred)
    }

  let rec every = (t, pred) =>
    switch t {
    | Empty => true
    | Node({left, key, value, right}) =>
      every(left, pred) && pred(key, value) && every(right, pred)
    }

  let rec find = (t, pred) =>
    switch t {
    | Empty => None
    | Node({left, key, value, right}) =>
      switch find(left, pred) {
      | Some(_) as found => found
      | None =>
        if pred(key, value) {
          Some((key, value))
        } else {
          find(right, pred)
        }
      }
    }

  let rec split = (t, key, cmp) =>
    switch t {
    | Empty => (Empty, None, Empty)
    | Node({left, key: k, value: v, right}) =>
      let c = cmp(key, k)
      if Ordering.isLess(c) {
        let (ll, pres, rl) = split(left, key, cmp)
        (ll, pres, join(rl, k, v, right))
      } else if Ordering.isGreater(c) {
        let (lr, pres, rr) = split(right, key, cmp)
        (join(left, k, v, lr), pres, rr)
      } else {
        (left, Some(v), right)
      }
    }

  let rec unionWith = (t1, t2, combine, cmp) =>
    switch (t1, t2) {
    | (Empty, t) => t
    | (t, Empty) => t
    | (
        Node({left: l1, key: k1, value: v1, right: r1, height: h1}),
        Node({left: l2, key: k2, value: v2, right: r2, height: h2}),
      ) =>
      if h1 >= h2 {
        let (l2', v2Opt, r2') = split(t2, k1, cmp)
        let l = unionWith(l1, l2', combine, cmp)
        let r = unionWith(r1, r2', combine, cmp)
        let v = switch v2Opt {
        | None => v1
        | Some(v2') => combine(v1, v2')
        }
        join(l, k1, v, r)
      } else {
        let (l1', v1Opt, r1') = split(t1, k2, cmp)
        let l = unionWith(l1', l2, combine, cmp)
        let r = unionWith(r1', r2, combine, cmp)
        let v = switch v1Opt {
        | None => v2
        | Some(v1') => combine(v1', v2)
        }
        join(l, k2, v, r)
      }
    }

  let rec merge = (t1, t2, f, cmp) =>
    switch (t1, t2) {
    | (Empty, Empty) => Empty
    | (Node({left: l1, key: k1, value: v1, right: r1, height: h1}), _) if h1 >= height(t2) =>
      let (l2, v2Opt, r2) = split(t2, k1, cmp)
      let l = merge(l1, l2, f, cmp)
      let vOpt = f(k1, Some(v1), v2Opt)
      let r = merge(r1, r2, f, cmp)
      concatOrJoin(l, k1, vOpt, r)
    | (_, Node({left: l2, key: k2, value: v2, right: r2})) =>
      let (l1, v1Opt, r1) = split(t1, k2, cmp)
      let l = merge(l1, l2, f, cmp)
      let vOpt = f(k2, v1Opt, Some(v2))
      let r = merge(r1, r2, f, cmp)
      concatOrJoin(l, k2, vOpt, r)
    | (_, Empty) => Empty
    }

  let restrictKeys = (t, pred) => filterWithKey(t, (k, _) => pred(k))

  let withoutKeys = (t, pred) => filterWithKey(t, (k, _) => !pred(k))

  let rec minEntry = t =>
    switch t {
    | Empty => None
    | Node({left: Empty, key, value}) => Some((key, value))
    | Node({left}) => minEntry(left)
    }

  let rec maxEntry = t =>
    switch t {
    | Empty => None
    | Node({key, value, right: Empty}) => Some((key, value))
    | Node({right}) => maxEntry(right)
    }

  type rec enum<'k, 'v> =
    | End
    | More('k, 'v, t<'k, 'v>, enum<'k, 'v>)

  let rec consEnum = (t, e) =>
    switch t {
    | Empty => e
    | Node({left, key, value, right}) => consEnum(left, More(key, value, right, e))
    }

  let rec equalAux = (e1, e2, eqVal, cmp) =>
    switch (e1, e2) {
    | (End, End) => true
    | (End, _) | (_, End) => false
    | (More(k1, v1, r1, e1'), More(k2, v2, r2, e2')) =>
      Ordering.isEqual(cmp(k1, k2)) &&
      eqVal(v1, v2) &&
      equalAux(consEnum(r1, e1'), consEnum(r2, e2'), eqVal, cmp)
    }

  let equal = (t1, t2, eqVal, cmp) => equalAux(consEnum(t1, End), consEnum(t2, End), eqVal, cmp)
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
