module type Ord = {
  type t
  let compare: (t, t) => Ordering.t
}

module type S = {
  type a
  type t

  let empty: t
  let singleton: a => t
  let fromArray: array<a> => t
  let toArray: t => array<a>
  let fromList: list<a> => t
  let toList: t => list<a>

  let size: t => int
  let isEmpty: t => bool
  let has: (t, a) => bool
  let add: (t, a) => t
  let delete: (t, a) => t
  let toggle: (t, a) => t

  let union: (t, t) => t
  let intersection: (t, t) => t
  let difference: (t, t) => t
  let symmetricDifference: (t, t) => t

  let isSubsetOf: (t, t) => bool
  let isSupersetOf: (t, t) => bool
  let isDisjointFrom: (t, t) => bool
  let equal: (t, t) => bool
  let compare: (t, t) => Ordering.t

  let min: t => option<a>
  let max: t => option<a>
  let popMin: t => option<(a, t)>
  let popMax: t => option<(a, t)>
  let split: (t, a) => (t, bool, t)

  let filter: (t, a => bool) => t
  let partition: (t, a => bool) => (t, t)
  let forEach: (t, a => unit) => unit
  let reduce: (t, 'acc, ('acc, a) => 'acc) => 'acc
  let reduceRight: (t, 'acc, ('acc, a) => 'acc) => 'acc
  let some: (t, a => bool) => bool
  let every: (t, a => bool) => bool
  let find: (t, a => bool) => option<a>
}

module Tree = {
  type rec node<'a> = {
    mutable left: t<'a>,
    value: 'a,
    mutable right: t<'a>,
    mutable height: int,
  }
  and t<'a> = option<node<'a>>

  type rec enum<'a> =
    | End
    | More('a, t<'a>, enum<'a>)

  let empty = None

  let height = t =>
    switch t {
    | None => 0
    | Some(n) => n.height
    }

  let calcHeight = (a, b) => (a >= b ? a : b) + 1

  let create = (left, value, right) => {
    let hl = height(left)
    let hr = height(right)
    Some({left, value, right, height: calcHeight(hl, hr)})
  }

  let singleton = value => Some({left: None, value, right: None, height: 1})

  let bal = (left, value, right) => {
    let hl = height(left)
    let hr = height(right)
    if hl > hr + 2 {
      switch left {
      | None => create(left, value, right)
      | Some({left: ll, value: lv, right: lr}) =>
        if height(ll) >= height(lr) {
          create(ll, lv, create(lr, value, right))
        } else {
          switch lr {
          | None => create(left, value, right)
          | Some({left: lrl, value: lrv, right: lrr}) =>
            create(create(ll, lv, lrl), lrv, create(lrr, value, right))
          }
        }
      }
    } else if hr > hl + 2 {
      switch right {
      | None => create(left, value, right)
      | Some({left: rl, value: rv, right: rr}) =>
        if height(rr) >= height(rl) {
          create(create(left, value, rl), rv, rr)
        } else {
          switch rl {
          | None => create(left, value, right)
          | Some({left: rll, value: rlv, right: rlr}) =>
            create(create(left, value, rll), rlv, create(rlr, rv, rr))
          }
        }
      }
    } else {
      Some({left, value, right, height: calcHeight(hl, hr)})
    }
  }

  let rec addMinElement = (x, t) =>
    switch t {
    | None => singleton(x)
    | Some({left, value, right}) => bal(addMinElement(x, left), value, right)
    }

  let rec addMaxElement = (x, t) =>
    switch t {
    | None => singleton(x)
    | Some({left, value, right}) => bal(left, value, addMaxElement(x, right))
    }

  let rec join = (left, value, right) =>
    switch (left, right) {
    | (None, _) => addMinElement(value, right)
    | (_, None) => addMaxElement(value, left)
    | (
        Some({left: ll, value: lv, right: lr, height: lh}),
        Some({left: rl, value: rv, right: rr, height: rh}),
      ) =>
      if lh > rh + 2 {
        bal(ll, lv, join(lr, value, right))
      } else if rh > lh + 2 {
        bal(join(left, value, rl), rv, rr)
      } else {
        create(left, value, right)
      }
    }

  let rec min = t =>
    switch t {
    | None => None
    | Some({left: None, value}) => Some(value)
    | Some({left}) => min(left)
    }

  let rec max = t =>
    switch t {
    | None => None
    | Some({value, right: None}) => Some(value)
    | Some({right}) => max(right)
    }

  let rec popMin = t =>
    switch t {
    | None => None
    | Some({left: None, value, right}) => Some((value, right))
    | Some({left, value, right}) =>
      switch popMin(left) {
      | None => Some((value, right))
      | Some((minVal, newLeft)) => Some((minVal, bal(newLeft, value, right)))
      }
    }

  let rec popMax = t =>
    switch t {
    | None => None
    | Some({left, value, right: None}) => Some((value, left))
    | Some({left, value, right}) =>
      switch popMax(right) {
      | None => Some((value, left))
      | Some((maxVal, newRight)) => Some((maxVal, bal(left, value, newRight)))
      }
    }

  let merge = (t1, t2) =>
    switch (t1, t2) {
    | (None, t) => t
    | (t, None) => t
    | (_, _) =>
      switch popMin(t2) {
      | None => t1
      | Some((minVal, rest2)) => bal(t1, minVal, rest2)
      }
    }

  let concat = (t1, t2) =>
    switch (t1, t2) {
    | (None, t) => t
    | (t, None) => t
    | (_, _) =>
      switch popMin(t2) {
      | None => t1
      | Some((minVal, rest2)) => join(t1, minVal, rest2)
      }
    }

  let isEmpty = t =>
    switch t {
    | None => true
    | Some(_) => false
    }

  let rec size = t =>
    switch t {
    | None => 0
    | Some({left, right}) => size(left) + 1 + size(right)
    }

  let rec has = (t, x, cmp) =>
    switch t {
    | None => false
    | Some({left, value, right}) =>
      let c = cmp(x, value)
      if c == Ordering.equal {
        true
      } else if c < Ordering.equal {
        has(left, x, cmp)
      } else {
        has(right, x, cmp)
      }
    }

  let rec add = (t, x, cmp) =>
    switch t {
    | None => singleton(x)
    | Some({left, value, right}) =>
      let c = cmp(x, value)
      if c == Ordering.equal {
        t
      } else if c < Ordering.equal {
        let newLeft = add(left, x, cmp)
        if newLeft === left {
          t
        } else {
          bal(newLeft, value, right)
        }
      } else {
        let newRight = add(right, x, cmp)
        if newRight === right {
          t
        } else {
          bal(left, value, newRight)
        }
      }
    }

  let rec delete = (t, x, cmp) =>
    switch t {
    | None => None
    | Some({left, value, right}) =>
      let c = cmp(x, value)
      if c == Ordering.equal {
        merge(left, right)
      } else if c < Ordering.equal {
        let newLeft = delete(left, x, cmp)
        if newLeft === left {
          t
        } else {
          bal(newLeft, value, right)
        }
      } else {
        let newRight = delete(right, x, cmp)
        if newRight === right {
          t
        } else {
          bal(left, value, newRight)
        }
      }
    }

  let rec toggle = (t, x, cmp) =>
    switch t {
    | None => singleton(x)
    | Some({left, value, right}) =>
      let c = cmp(x, value)
      if c == Ordering.equal {
        merge(left, right)
      } else if c < Ordering.equal {
        bal(toggle(left, x, cmp), value, right)
      } else {
        bal(left, value, toggle(right, x, cmp))
      }
    }

  let rec splitNoPivot = (t, x, cmp) =>
    switch t {
    | None => (None, None)
    | Some({left, value, right}) =>
      let c = cmp(x, value)
      if c == Ordering.equal {
        (left, right)
      } else if c < Ordering.equal {
        let (ll, rl) = splitNoPivot(left, x, cmp)
        (ll, join(rl, value, right))
      } else {
        let (lr, rr) = splitNoPivot(right, x, cmp)
        (join(left, value, lr), rr)
      }
    }

  let rec splitPivot = (t, x, pres: ref<bool>, cmp) =>
    switch t {
    | None => (None, None)
    | Some({left, value, right}) =>
      let c = cmp(x, value)
      if c == Ordering.equal {
        pres.contents = true
        (left, right)
      } else if c < Ordering.equal {
        let (ll, rl) = splitPivot(left, x, pres, cmp)
        (ll, join(rl, value, right))
      } else {
        let (lr, rr) = splitPivot(right, x, pres, cmp)
        (join(left, value, lr), rr)
      }
    }

  let split = (t, x, cmp) => {
    let pres = ref(false)
    let (l, r) = splitPivot(t, x, pres, cmp)
    (l, pres.contents, r)
  }

  let rec union = (s1, s2, cmp) =>
    switch (s1, s2) {
    | (None, t2) => t2
    | (t1, None) => t1
    | (
        Some({left: l1, value: v1, right: r1, height: h1}),
        Some({left: l2, value: v2, right: r2, height: h2}),
      ) =>
      if s1 === s2 {
        s1
      } else if h1 >= h2 {
        if h2 == 1 {
          add(s1, v2, cmp)
        } else {
          let (l2s, r2s) = splitNoPivot(s2, v1, cmp)
          join(union(l1, l2s, cmp), v1, union(r1, r2s, cmp))
        }
      } else if h1 == 1 {
        add(s2, v1, cmp)
      } else {
        let (l1s, r1s) = splitNoPivot(s1, v2, cmp)
        join(union(l1s, l2, cmp), v2, union(r1s, r2, cmp))
      }
    }

  let rec intersection = (s1, s2, cmp) =>
    switch (s1, s2) {
    | (None, _) | (_, None) => None
    | (Some({left: l1, value: v1, right: r1}), t2) =>
      if s1 === s2 {
        s1
      } else {
        let pres = ref(false)
        let (l2, r2) = splitPivot(t2, v1, pres, cmp)
        if pres.contents {
          join(intersection(l1, l2, cmp), v1, intersection(r1, r2, cmp))
        } else {
          concat(intersection(l1, l2, cmp), intersection(r1, r2, cmp))
        }
      }
    }

  let rec difference = (s1, s2, cmp) =>
    switch (s1, s2) {
    | (None, _) => None
    | (t1, None) => t1
    | (Some({left: l1, value: v1, right: r1}), t2) =>
      if s1 === s2 {
        None
      } else {
        let pres = ref(false)
        let (l2, r2) = splitPivot(t2, v1, pres, cmp)
        if pres.contents {
          concat(difference(l1, l2, cmp), difference(r1, r2, cmp))
        } else {
          join(difference(l1, l2, cmp), v1, difference(r1, r2, cmp))
        }
      }
    }

  let rec symmetricDifference = (s1, s2, cmp) =>
    switch (s1, s2) {
    | (None, t2) => t2
    | (t1, None) => t1
    | (Some({left: l1, value: v1, right: r1}), t2) =>
      if s1 === s2 {
        None
      } else {
        let pres = ref(false)
        let (l2, r2) = splitPivot(t2, v1, pres, cmp)
        if pres.contents {
          concat(symmetricDifference(l1, l2, cmp), symmetricDifference(r1, r2, cmp))
        } else {
          join(symmetricDifference(l1, l2, cmp), v1, symmetricDifference(r1, r2, cmp))
        }
      }
    }

  let rec consEnum = (t, e) =>
    switch t {
    | None => e
    | Some({left, value, right}) => consEnum(left, More(value, right, e))
    }

  let compare = (s1, s2, cmp) =>
    if s1 === s2 {
      Ordering.equal
    } else {
      let rec loop = (e1, e2) =>
        switch (e1, e2) {
        | (End, End) => Ordering.equal
        | (End, More(_)) => Ordering.less
        | (More(_), End) => Ordering.greater
        | (More(v1, r1, t1), More(v2, r2, t2)) =>
          let c = cmp(v1, v2)
          if c != Ordering.equal {
            c
          } else {
            loop(consEnum(r1, t1), consEnum(r2, t2))
          }
        }
      loop(consEnum(s1, End), consEnum(s2, End))
    }

  let equal = (s1, s2, cmp) => compare(s1, s2, cmp) == Ordering.equal

  let rec isSubsetOf = (s1, s2, cmp) =>
    switch (s1, s2) {
    | (None, _) => true
    | (_, None) => false
    | (Some({left: l1, value: v1, right: r1}), Some({left: l2, value: v2, right: r2})) =>
      if s1 === s2 {
        true
      } else {
        let c = cmp(v1, v2)
        if c == Ordering.equal {
          isSubsetOf(l1, l2, cmp) && isSubsetOf(r1, r2, cmp)
        } else if c < Ordering.equal {
          isSubsetOf(Some({left: l1, value: v1, right: None, height: 0}), l2, cmp) &&
          isSubsetOf(r1, s2, cmp)
        } else {
          isSubsetOf(Some({left: None, value: v1, right: r1, height: 0}), r2, cmp) &&
          isSubsetOf(l1, s2, cmp)
        }
      }
    }

  let isSupersetOf = (s1, s2, cmp) => isSubsetOf(s2, s1, cmp)

  let isDisjointFrom = (s1, s2, cmp) =>
    switch (s1, s2) {
    | (None, _) | (_, None) => true
    | _ =>
      if s1 === s2 {
        false
      } else {
        let rec loop = (e1, e2) =>
          switch (e1, e2) {
          | (End, _) | (_, End) => true
          | (More(v1, r1, t1), More(v2, r2, t2)) =>
            let c = cmp(v1, v2)
            if c == Ordering.equal {
              false
            } else if c < Ordering.equal {
              loop(consEnum(r1, t1), e2)
            } else {
              loop(e1, consEnum(r2, t2))
            }
          }
        loop(consEnum(s1, End), consEnum(s2, End))
      }
    }

  let balMutate = (nt: node<'a>): node<'a> => {
    let l = nt.left
    let r = nt.right
    let hl = height(l)
    let hr = height(r)
    if hl > 2 + hr {
      switch l {
      | None => nt
      | Some(ln) =>
        let ll = ln.left
        let lr = ln.right
        if height(ll) >= height(lr) {
          nt.height = calcHeight(height(lr), hr)
          nt.left = lr
          ln.right = Some(nt)
          ln.height = calcHeight(height(ll), nt.height)
          ln
        } else {
          switch lr {
          | None => nt
          | Some(lrn) =>
            let lrl = lrn.left
            let lrr = lrn.right
            ln.right = lrl
            ln.height = calcHeight(height(ll), height(lrl))
            nt.left = lrr
            nt.height = calcHeight(height(lrr), hr)
            lrn.left = Some(ln)
            lrn.right = Some(nt)
            lrn.height = calcHeight(ln.height, nt.height)
            lrn
          }
        }
      }
    } else if hr > 2 + hl {
      switch r {
      | None => nt
      | Some(rn) =>
        let rl = rn.left
        let rr = rn.right
        if height(rr) >= height(rl) {
          nt.height = calcHeight(hl, height(rl))
          nt.right = rl
          rn.left = Some(nt)
          rn.height = calcHeight(nt.height, height(rr))
          rn
        } else {
          switch rl {
          | None => nt
          | Some(rln) =>
            let rll = rln.left
            let rlr = rln.right
            nt.right = rll
            nt.height = calcHeight(hl, height(rll))
            rn.left = rlr
            rn.height = calcHeight(height(rlr), height(rr))
            rln.left = Some(nt)
            rln.right = Some(rn)
            rln.height = calcHeight(nt.height, rn.height)
            rln
          }
        }
      }
    } else {
      nt.height = calcHeight(hl, hr)
      nt
    }
  }

  let rec addMutate = (t, x, cmp) =>
    switch t {
    | None => singleton(x)
    | Some(nt) =>
      let c = cmp(x, nt.value)
      if c == Ordering.equal {
        t
      } else if c < Ordering.equal {
        nt.left = addMutate(nt.left, x, cmp)
        Some(balMutate(nt))
      } else {
        nt.right = addMutate(nt.right, x, cmp)
        Some(balMutate(nt))
      }
    }

  let rec fromSortedArrayAux = (arr, off, len) =>
    switch len {
    | 0 => None
    | 1 => singleton(Array.getUnsafe(arr, off))
    | 2 =>
      let x0 = Array.getUnsafe(arr, off)
      let x1 = Array.getUnsafe(arr, off + 1)
      Some({left: singleton(x0), value: x1, right: None, height: 2})
    | 3 =>
      let x0 = Array.getUnsafe(arr, off)
      let x1 = Array.getUnsafe(arr, off + 1)
      let x2 = Array.getUnsafe(arr, off + 2)
      Some({left: singleton(x0), value: x1, right: singleton(x2), height: 2})
    | _ =>
      let nl = len / 2
      let left = fromSortedArrayAux(arr, off, nl)
      let mid = Array.getUnsafe(arr, off + nl)
      let right = fromSortedArrayAux(arr, off + nl + 1, len - nl - 1)
      create(left, mid, right)
    }

  let rec fromSortedArrayRevAux = (arr, off, len) =>
    switch len {
    | 0 => None
    | 1 => singleton(Array.getUnsafe(arr, off))
    | 2 =>
      let x0 = Array.getUnsafe(arr, off)
      let x1 = Array.getUnsafe(arr, off - 1)
      Some({left: singleton(x0), value: x1, right: None, height: 2})
    | 3 =>
      let x0 = Array.getUnsafe(arr, off)
      let x1 = Array.getUnsafe(arr, off - 1)
      let x2 = Array.getUnsafe(arr, off - 2)
      Some({left: singleton(x0), value: x1, right: singleton(x2), height: 2})
    | _ =>
      let nl = len / 2
      let left = fromSortedArrayRevAux(arr, off, nl)
      let mid = Array.getUnsafe(arr, off - nl)
      let right = fromSortedArrayRevAux(arr, off - nl - 1, len - nl - 1)
      create(left, mid, right)
    }

  let strictlySortedLength = (arr, cmp) => {
    let len = Array.length(arr)
    switch len {
    | 0 | 1 => len
    | _ =>
      let x0 = Array.getUnsafe(arr, 0)
      let x1 = Array.getUnsafe(arr, 1)
      let c = cmp(x0, x1)
      if c == Ordering.equal {
        1
      } else if c < Ordering.equal {
        let rec asc = (prev, i) =>
          if i >= len {
            len
          } else {
            let cur = Array.getUnsafe(arr, i)
            if cmp(prev, cur) < Ordering.equal {
              asc(cur, i + 1)
            } else {
              i
            }
          }
        asc(x1, 2)
      } else {
        let rec desc = (prev, i) =>
          if i >= len {
            -len
          } else {
            let cur = Array.getUnsafe(arr, i)
            if cmp(prev, cur) > Ordering.equal {
              desc(cur, i + 1)
            } else {
              -i
            }
          }
        desc(x1, 2)
      }
    }
  }

  let fromArray = (arr, cmp) => {
    let len = Array.length(arr)
    if len == 0 {
      None
    } else {
      let next = strictlySortedLength(arr, cmp)
      let (result, start) = if next >= 0 {
        (fromSortedArrayAux(arr, 0, next), next)
      } else {
        let n = -next
        (fromSortedArrayRevAux(arr, n - 1, n), n)
      }
      let rec loop = (acc, i) =>
        if i >= len {
          acc
        } else {
          loop(addMutate(acc, Array.getUnsafe(arr, i), cmp), i + 1)
        }
      loop(result, start)
    }
  }

  let toArray = t => {
    let out = []
    let rec visit = node =>
      switch node {
      | None => ()
      | Some({left, value, right}) =>
        visit(left)
        Array.push(out, value)
        visit(right)
      }
    visit(t)
    out
  }

  let fromList = (xs, cmp) => {
    let rec loop = (rest, acc) =>
      switch rest {
      | list{} => acc
      | list{head, ...tail} => loop(tail, addMutate(acc, head, cmp))
      }
    loop(xs, None)
  }

  let toList = t => {
    let rec visit = (node, acc) =>
      switch node {
      | None => acc
      | Some({left, value, right}) => visit(left, list{value, ...visit(right, acc)})
      }
    visit(t, list{})
  }

  let rec filter = (t, pred) =>
    switch t {
    | None => None
    | Some({left, value, right}) =>
      let newLeft = filter(left, pred)
      let keep = pred(value)
      let newRight = filter(right, pred)
      if keep {
        if newLeft === left && newRight === right {
          t
        } else {
          join(newLeft, value, newRight)
        }
      } else {
        concat(newLeft, newRight)
      }
    }

  let rec partition = (t, pred) =>
    switch t {
    | None => (None, None)
    | Some({left, value, right}) =>
      let (lt, lf) = partition(left, pred)
      let keep = pred(value)
      let (rt, rf) = partition(right, pred)
      if keep {
        (join(lt, value, rt), concat(lf, rf))
      } else {
        (concat(lt, rt), join(lf, value, rf))
      }
    }

  let rec forEach = (t, f) =>
    switch t {
    | None => ()
    | Some({left, value, right}) =>
      forEach(left, f)
      f(value)
      forEach(right, f)
    }

  let rec reduce = (t, init, f) =>
    switch t {
    | None => init
    | Some({left, value, right}) =>
      let accLeft = reduce(left, init, f)
      let accMid = f(accLeft, value)
      reduce(right, accMid, f)
    }

  let rec reduceRight = (t, init, f) =>
    switch t {
    | None => init
    | Some({left, value, right}) =>
      let accRight = reduceRight(right, init, f)
      let accMid = f(accRight, value)
      reduceRight(left, accMid, f)
    }

  let rec some = (t, pred) =>
    switch t {
    | None => false
    | Some({left, value, right}) => some(left, pred) || pred(value) || some(right, pred)
    }

  let rec every = (t, pred) =>
    switch t {
    | None => true
    | Some({left, value, right}) => every(left, pred) && pred(value) && every(right, pred)
    }

  let rec find = (t, pred) =>
    switch t {
    | None => None
    | Some({left, value, right}) =>
      switch find(left, pred) {
      | Some(_) as found => found
      | None =>
        if pred(value) {
          Some(value)
        } else {
          find(right, pred)
        }
      }
    }
}

let makeWithOrd = (type elem, ~cmp: (elem, elem) => Ordering.t): module(S with
  type a = elem
  and type t = Tree.t<elem>
) => {
  module M = {
    type a = elem
    type t = Tree.t<elem>

    let empty = Tree.empty
    let singleton = Tree.singleton
    let fromArray = arr => Tree.fromArray(arr, cmp)
    let toArray = Tree.toArray
    let fromList = xs => Tree.fromList(xs, cmp)
    let toList = Tree.toList

    let size = Tree.size
    let isEmpty = Tree.isEmpty
    let has = (s, x) => Tree.has(s, x, cmp)
    let add = (s, x) => Tree.add(s, x, cmp)
    let delete = (s, x) => Tree.delete(s, x, cmp)
    let toggle = (s, x) => Tree.toggle(s, x, cmp)

    let union = (s1, s2) => Tree.union(s1, s2, cmp)
    let intersection = (s1, s2) => Tree.intersection(s1, s2, cmp)
    let difference = (s1, s2) => Tree.difference(s1, s2, cmp)
    let symmetricDifference = (s1, s2) => Tree.symmetricDifference(s1, s2, cmp)

    let isSubsetOf = (s1, s2) => Tree.isSubsetOf(s1, s2, cmp)
    let isSupersetOf = (s1, s2) => Tree.isSupersetOf(s1, s2, cmp)
    let isDisjointFrom = (s1, s2) => Tree.isDisjointFrom(s1, s2, cmp)
    let equal = (s1, s2) => Tree.equal(s1, s2, cmp)
    let compare = (s1, s2) => Tree.compare(s1, s2, cmp)

    let min = Tree.min
    let max = Tree.max
    let popMin = Tree.popMin
    let popMax = Tree.popMax
    let split = (s, x) => Tree.split(s, x, cmp)

    let filter = Tree.filter
    let partition = Tree.partition
    let forEach = Tree.forEach
    let reduce = Tree.reduce
    let reduceRight = Tree.reduceRight
    let some = Tree.some
    let every = Tree.every
    let find = Tree.find
  }
  module(M)
}

module Make = (Elem: Ord): (S with type a = Elem.t) => {
  include unpack(makeWithOrd(~cmp=Elem.compare): S with type a = Elem.t and type t = Tree.t<Elem.t>)
}

module OrdInt: Ord with type t = int = {
  type t = int
  let compare = Int.compare
}

module OrdString: Ord with type t = string = {
  type t = string
  let compare = String.compare
}

module OrdFloat: Ord with type t = float = {
  type t = float
  let compare = (a, b) =>
    switch (Float.isNaN(a), Float.isNaN(b)) {
    | (true, true) => Ordering.equal
    | (true, false) => Ordering.less
    | (false, true) => Ordering.greater
    | (false, false) => Float.compare(a, b)
    }
}

module OrdBigInt: Ord with type t = BigInt.t = {
  type t = BigInt.t
  let compare = Stdlib__BigInt_Ext.compare
}

module OrdTuple2 = (A: Ord, B: Ord): (Ord with type t = (A.t, B.t)) => {
  type t = (A.t, B.t)
  let compare = ((a1, b1), (a2, b2)) => {
    let c = A.compare(a1, a2)
    if Ordering.isEqual(c) {
      B.compare(b1, b2)
    } else {
      c
    }
  }
}

module OrdTuple3 = (A: Ord, B: Ord, C: Ord): (Ord with type t = (A.t, B.t, C.t)) => {
  type t = (A.t, B.t, C.t)
  let compare = ((a1, b1, c1), (a2, b2, c2)) => {
    let ca = A.compare(a1, a2)
    if !Ordering.isEqual(ca) {
      ca
    } else {
      let cb = B.compare(b1, b2)
      if !Ordering.isEqual(cb) {
        cb
      } else {
        C.compare(c1, c2)
      }
    }
  }
}

module Value = {
  module Int = Make(OrdInt)
  module String = Make(OrdString)
  module Float = Make(OrdFloat)
  module BigInt = Make(OrdBigInt)

  module Tuple2 = {
    module Make = (A: Ord, B: Ord) => Make(OrdTuple2(A, B))

    module IntInt = Make(OrdInt, OrdInt)
    module IntString = Make(OrdInt, OrdString)
    module StringInt = Make(OrdString, OrdInt)
    module FloatFloat = Make(OrdFloat, OrdFloat)
  }

  module Tuple3 = {
    module Make = (A: Ord, B: Ord, C: Ord) => Make(OrdTuple3(A, B, C))

    module IntIntInt = Make(OrdInt, OrdInt, OrdInt)
    module FloatFloatFloat = Make(OrdFloat, OrdFloat, OrdFloat)
  }
}
