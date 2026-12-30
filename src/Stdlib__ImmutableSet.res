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
  type rec t<'a> =
    | Empty
    | Node({left: t<'a>, value: 'a, right: t<'a>, height: int})

  type rec enum<'a> =
    | End
    | More('a, t<'a>, enum<'a>)

  let empty = Empty

  let height = t =>
    switch t {
    | Empty => 0
    | Node({height}) => height
    }

  let create = (left, value, right) => {
    let hl = height(left)
    let hr = height(right)
    Node({left, value, right, height: (hl >= hr ? hl : hr) + 1})
  }

  let singleton = value => Node({left: Empty, value, right: Empty, height: 1})

  let bal = (left, value, right) => {
    let hl = height(left)
    let hr = height(right)
    if hl > hr + 2 {
      switch left {
      | Empty => create(left, value, right)
      | Node({left: ll, value: lv, right: lr}) =>
        if height(ll) >= height(lr) {
          create(ll, lv, create(lr, value, right))
        } else {
          switch lr {
          | Empty => create(left, value, right)
          | Node({left: lrl, value: lrv, right: lrr}) =>
            create(create(ll, lv, lrl), lrv, create(lrr, value, right))
          }
        }
      }
    } else if hr > hl + 2 {
      switch right {
      | Empty => create(left, value, right)
      | Node({left: rl, value: rv, right: rr}) =>
        if height(rr) >= height(rl) {
          create(create(left, value, rl), rv, rr)
        } else {
          switch rl {
          | Empty => create(left, value, right)
          | Node({left: rll, value: rlv, right: rlr}) =>
            create(create(left, value, rll), rlv, create(rlr, rv, rr))
          }
        }
      }
    } else {
      Node({left, value, right, height: (hl >= hr ? hl : hr) + 1})
    }
  }

  let rec addMinElement = (x, t) =>
    switch t {
    | Empty => singleton(x)
    | Node({left, value, right}) => bal(addMinElement(x, left), value, right)
    }

  let rec addMaxElement = (x, t) =>
    switch t {
    | Empty => singleton(x)
    | Node({left, value, right}) => bal(left, value, addMaxElement(x, right))
    }

  let rec join = (left, value, right) =>
    switch (left, right) {
    | (Empty, _) => addMinElement(value, right)
    | (_, Empty) => addMaxElement(value, left)
    | (
        Node({left: ll, value: lv, right: lr, height: lh}),
        Node({left: rl, value: rv, right: rr, height: rh}),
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
    | Empty => None
    | Node({left: Empty, value}) => Some(value)
    | Node({left}) => min(left)
    }

  let rec max = t =>
    switch t {
    | Empty => None
    | Node({value, right: Empty}) => Some(value)
    | Node({right}) => max(right)
    }

  let rec popMin = t =>
    switch t {
    | Empty => None
    | Node({left: Empty, value, right}) => Some((value, right))
    | Node({left, value, right}) =>
      switch popMin(left) {
      | None => Some((value, right))
      | Some((minVal, newLeft)) => Some((minVal, bal(newLeft, value, right)))
      }
    }

  let rec popMax = t =>
    switch t {
    | Empty => None
    | Node({left, value, right: Empty}) => Some((value, left))
    | Node({left, value, right}) =>
      switch popMax(right) {
      | None => Some((value, left))
      | Some((maxVal, newRight)) => Some((maxVal, bal(left, value, newRight)))
      }
    }

  let merge = (t1, t2) =>
    switch (t1, t2) {
    | (Empty, t) => t
    | (t, Empty) => t
    | (_, _) =>
      switch popMin(t2) {
      | None => t1
      | Some((minVal, rest2)) => bal(t1, minVal, rest2)
      }
    }

  let concat = (t1, t2) =>
    switch (t1, t2) {
    | (Empty, t) => t
    | (t, Empty) => t
    | (_, _) =>
      switch popMin(t2) {
      | None => t1
      | Some((minVal, rest2)) => join(t1, minVal, rest2)
      }
    }

  let isEmpty = t =>
    switch t {
    | Empty => true
    | Node(_) => false
    }

  let rec size = t =>
    switch t {
    | Empty => 0
    | Node({left, right}) => size(left) + 1 + size(right)
    }

  let rec has = (t, x, cmp) =>
    switch t {
    | Empty => false
    | Node({left, value, right}) =>
      let c = cmp(x, value)
      if Ordering.isEqual(c) {
        true
      } else if Ordering.isLess(c) {
        has(left, x, cmp)
      } else {
        has(right, x, cmp)
      }
    }

  let rec add = (t, x, cmp) =>
    switch t {
    | Empty => singleton(x)
    | Node({left, value, right}) =>
      let c = cmp(x, value)
      if Ordering.isEqual(c) {
        t
      } else if Ordering.isLess(c) {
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
    | Empty => Empty
    | Node({left, value, right}) =>
      let c = cmp(x, value)
      if Ordering.isEqual(c) {
        merge(left, right)
      } else if Ordering.isLess(c) {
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
    | Empty => singleton(x)
    | Node({left, value, right}) =>
      let c = cmp(x, value)
      if Ordering.isEqual(c) {
        merge(left, right)
      } else if Ordering.isLess(c) {
        bal(toggle(left, x, cmp), value, right)
      } else {
        bal(left, value, toggle(right, x, cmp))
      }
    }

  let rec split = (t, x, cmp) =>
    switch t {
    | Empty => (Empty, false, Empty)
    | Node({left, value, right}) =>
      let c = cmp(x, value)
      if Ordering.isEqual(c) {
        (left, true, right)
      } else if Ordering.isLess(c) {
        let (ll, present, rl) = split(left, x, cmp)
        (ll, present, join(rl, value, right))
      } else {
        let (lr, present, rr) = split(right, x, cmp)
        (join(left, value, lr), present, rr)
      }
    }

  let rec union = (s1, s2, cmp) =>
    switch (s1, s2) {
    | (Empty, t2) => t2
    | (t1, Empty) => t1
    | (
        Node({left: l1, value: v1, right: r1, height: h1}),
        Node({left: l2, value: v2, right: r2, height: h2}),
      ) =>
      if s1 === s2 {
        s1
      } else if h1 >= h2 {
        if h2 == 1 {
          add(s1, v2, cmp)
        } else {
          let (l2s, _, r2s) = split(s2, v1, cmp)
          join(union(l1, l2s, cmp), v1, union(r1, r2s, cmp))
        }
      } else if h1 == 1 {
        add(s2, v1, cmp)
      } else {
        let (l1s, _, r1s) = split(s1, v2, cmp)
        join(union(l1s, l2, cmp), v2, union(r1s, r2, cmp))
      }
    }

  let rec intersection = (s1, s2, cmp) =>
    switch (s1, s2) {
    | (Empty, _) | (_, Empty) => Empty
    | (Node({left: l1, value: v1, right: r1}), t2) =>
      if s1 === s2 {
        s1
      } else {
        let (l2, present, r2) = split(t2, v1, cmp)
        if present {
          join(intersection(l1, l2, cmp), v1, intersection(r1, r2, cmp))
        } else {
          concat(intersection(l1, l2, cmp), intersection(r1, r2, cmp))
        }
      }
    }

  let rec difference = (s1, s2, cmp) =>
    switch (s1, s2) {
    | (Empty, _) => Empty
    | (t1, Empty) => t1
    | (Node({left: l1, value: v1, right: r1}), t2) =>
      if s1 === s2 {
        Empty
      } else {
        let (l2, present, r2) = split(t2, v1, cmp)
        if present {
          concat(difference(l1, l2, cmp), difference(r1, r2, cmp))
        } else {
          join(difference(l1, l2, cmp), v1, difference(r1, r2, cmp))
        }
      }
    }

  let rec symmetricDifference = (s1, s2, cmp) =>
    switch (s1, s2) {
    | (Empty, t2) => t2
    | (t1, Empty) => t1
    | (Node({left: l1, value: v1, right: r1}), t2) =>
      if s1 === s2 {
        Empty
      } else {
        let (l2, present, r2) = split(t2, v1, cmp)
        if present {
          concat(symmetricDifference(l1, l2, cmp), symmetricDifference(r1, r2, cmp))
        } else {
          join(symmetricDifference(l1, l2, cmp), v1, symmetricDifference(r1, r2, cmp))
        }
      }
    }

  let rec consEnum = (t, e) =>
    switch t {
    | Empty => e
    | Node({left, value, right}) => consEnum(left, More(value, right, e))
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
          if !Ordering.isEqual(c) {
            c
          } else {
            loop(consEnum(r1, t1), consEnum(r2, t2))
          }
        }
      loop(consEnum(s1, End), consEnum(s2, End))
    }

  let equal = (s1, s2, cmp) => Ordering.isEqual(compare(s1, s2, cmp))

  let rec isSubsetOf = (s1, s2, cmp) =>
    switch (s1, s2) {
    | (Empty, _) => true
    | (_, Empty) => false
    | (Node({left: l1, value: v1, right: r1}), Node({left: l2, value: v2, right: r2})) =>
      if s1 === s2 {
        true
      } else {
        let c = cmp(v1, v2)
        if Ordering.isEqual(c) {
          isSubsetOf(l1, l2, cmp) && isSubsetOf(r1, r2, cmp)
        } else if Ordering.isLess(c) {
          isSubsetOf(Node({left: l1, value: v1, right: Empty, height: 0}), l2, cmp) &&
          isSubsetOf(r1, s2, cmp)
        } else {
          isSubsetOf(Node({left: Empty, value: v1, right: r1, height: 0}), r2, cmp) &&
          isSubsetOf(l1, s2, cmp)
        }
      }
    }

  let isSupersetOf = (s1, s2, cmp) => isSubsetOf(s2, s1, cmp)

  let isDisjointFrom = (s1, s2, cmp) =>
    switch (s1, s2) {
    | (Empty, _) | (_, Empty) => true
    | _ =>
      if s1 === s2 {
        false
      } else {
        let rec loop = (e1, e2) =>
          switch (e1, e2) {
          | (End, _) | (_, End) => true
          | (More(v1, r1, t1), More(v2, r2, t2)) =>
            let c = cmp(v1, v2)
            if Ordering.isEqual(c) {
              false
            } else if Ordering.isLess(c) {
              loop(consEnum(r1, t1), e2)
            } else {
              loop(e1, consEnum(r2, t2))
            }
          }
        loop(consEnum(s1, End), consEnum(s2, End))
      }
    }

  let fromSortedUniqueArray = (arr, start, stop) => {
    let rec build = (lo, hi) =>
      if lo > hi {
        Empty
      } else if lo == hi {
        singleton(Array.getUnsafe(arr, lo))
      } else {
        let mid = lo + (hi - lo) / 2
        let left = build(lo, mid - 1)
        let right = build(mid + 1, hi)
        create(left, Array.getUnsafe(arr, mid), right)
      }
    build(start, stop)
  }

  let fromArray = (arr, cmp) => {
    let len = Array.length(arr)
    if len == 0 {
      Empty
    } else if len == 1 {
      singleton(Array.getUnsafe(arr, 0))
    } else {
      let sorted = Array.toSorted(arr, cmp)
      let first = Array.getUnsafe(sorted, 0)
      let unique = [first]
      let rec dedup = (i, prev) =>
        if i < len {
          let cur = Array.getUnsafe(sorted, i)
          if !Ordering.isEqual(cmp(prev, cur)) {
            Array.push(unique, cur)
            dedup(i + 1, cur)
          } else {
            dedup(i + 1, prev)
          }
        }
      dedup(1, first)
      fromSortedUniqueArray(unique, 0, Array.length(unique) - 1)
    }
  }

  let toArray = t => {
    let out = []
    let rec visit = node =>
      switch node {
      | Empty => ()
      | Node({left, value, right}) =>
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
      | list{head, ...tail} => loop(tail, add(acc, head, cmp))
      }
    loop(xs, Empty)
  }

  let toList = t => {
    let rec visit = (node, acc) =>
      switch node {
      | Empty => acc
      | Node({left, value, right}) => visit(left, list{value, ...visit(right, acc)})
      }
    visit(t, list{})
  }

  let rec filter = (t, pred) =>
    switch t {
    | Empty => Empty
    | Node({left, value, right}) =>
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
    | Empty => (Empty, Empty)
    | Node({left, value, right}) =>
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
    | Empty => ()
    | Node({left, value, right}) =>
      forEach(left, f)
      f(value)
      forEach(right, f)
    }

  let rec reduce = (t, init, f) =>
    switch t {
    | Empty => init
    | Node({left, value, right}) =>
      let accLeft = reduce(left, init, f)
      let accMid = f(accLeft, value)
      reduce(right, accMid, f)
    }

  let rec reduceRight = (t, init, f) =>
    switch t {
    | Empty => init
    | Node({left, value, right}) =>
      let accRight = reduceRight(right, init, f)
      let accMid = f(accRight, value)
      reduceRight(left, accMid, f)
    }

  let rec some = (t, pred) =>
    switch t {
    | Empty => false
    | Node({left, value, right}) => some(left, pred) || pred(value) || some(right, pred)
    }

  let rec every = (t, pred) =>
    switch t {
    | Empty => true
    | Node({left, value, right}) => every(left, pred) && pred(value) && every(right, pred)
    }

  let rec find = (t, pred) =>
    switch t {
    | Empty => None
    | Node({left, value, right}) =>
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
