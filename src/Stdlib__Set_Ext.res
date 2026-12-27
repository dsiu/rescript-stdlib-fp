module Serializable = Stdlib__Serializable
module JSONSerializable = Stdlib__JSONSerializable

module type S = {
  type a
  type t

  let make: unit => t

  let fromArray: array<a> => t
  let fromIterator: Iterator.t<a> => t

  let size: t => int
  let isEmpty: t => bool
  let clear: t => unit

  let add: (t, a) => unit
  let delete: (t, a) => bool
  let has: (t, a) => bool

  let forEach: (t, a => unit) => unit

  let values: t => Iterator.t<a>

  let difference: (t, t) => t
  let intersection: (t, t) => t
  let union: (t, t) => t
  let symmetricDifference: (t, t) => t
  let isSubsetOf: (t, t) => bool
  let isSupersetOf: (t, t) => bool
  let isDisjointFrom: (t, t) => bool

  let toArray: t => array<a>
  let ignore: t => unit
}

module type T = {
  type t
}

module Primitive = {
  let make = () => Set.make()

  let fromArray = arr => Set.fromArray(arr)
  let fromIterator = iter => Set.fromIterator(iter)

  let size = s => Set.size(s)
  let isEmpty = Set.isEmpty
  let clear = s => Set.clear(s)

  let add = (s, a) => Set.add(s, a)
  let delete = (s, a) => Set.delete(s, a)
  let has = (s, a) => Set.has(s, a)

  let forEach = (s, f) => Set.forEach(s, f)

  let values = s => Set.values(s)

  let difference = (s1, s2) => Set.difference(s1, s2)
  let intersection = (s1, s2) => Set.intersection(s1, s2)
  let union = (s1, s2) => Set.union(s1, s2)
  let symmetricDifference = (s1, s2) => Set.symmetricDifference(s1, s2)
  let isSubsetOf = (s1, s2) => Set.isSubsetOf(s1, s2)
  let isSupersetOf = (s1, s2) => Set.isSupersetOf(s1, s2)
  let isDisjointFrom = (s1, s2) => Set.isDisjointFrom(s1, s2)

  let toArray = s => Set.toArray(s)
  let ignore = s => Set.ignore(s)
}

let makePrimitive = (type a, ()): module(S with type a = a and type t = Set.t<a>) => {
  module M = {
    type a = a
    type t = Set.t<a>
    include Primitive
  }
  module(M)
}

let makeWithCodec = (type a e, ~encode: a => e, ~decodeUnsafe: e => a): module(S with
  type a = a
  and type t = Set.t<e>
) => {
  module M = {
    type a = a
    type t = Set.t<e>

    let make = Primitive.make

    let fromArray = arr => {
      let s = Set.make()
      arr->Array.forEach(a => Set.add(s, encode(a)))
      s
    }

    let fromIterator = iter => {
      let s = Set.make()
      iter->Iterator.forEach(a => Set.add(s, encode(a)))
      s
    }

    let size = Primitive.size
    let isEmpty = Primitive.isEmpty
    let clear = Primitive.clear

    let add = (t, a) => t->Set.add(encode(a))
    let delete = (t, a) => t->Set.delete(encode(a))
    let has = (t, a) => t->Set.has(encode(a))

    let forEach = (t, f) => t->Set.forEach(a => f(decodeUnsafe(a)))

    let values = t => t->Set.values->Iterator.map(decodeUnsafe)

    let difference = Primitive.difference
    let intersection = Primitive.intersection
    let union = Primitive.union
    let symmetricDifference = Primitive.symmetricDifference
    let isSubsetOf = Primitive.isSubsetOf
    let isSupersetOf = Primitive.isSupersetOf
    let isDisjointFrom = Primitive.isDisjointFrom

    let toArray = t => t->Set.toArray->Array.map(decodeUnsafe)
    let ignore = Primitive.ignore
  }
  module(M)
}

let makeWithSerializable = (
  type a,
  ~toString: a => string,
  ~fromString: string => option<a>,
): module(S with type a = a and type t = Set.t<string>) =>
  makeWithCodec(~encode=toString, ~decodeUnsafe=s => s->fromString->Option.getExn)

module MakeWithPrimitive = (T: T): (S with type a = T.t) => unpack(
  makePrimitive(): S with type a = T.t and type t = Set.t<T.t>
)

module MakeWithCodec = (Codec: Serializable.Codec): (S with type a = Codec.t) => unpack(
  makeWithCodec(~encode=Codec.encode, ~decodeUnsafe=Codec.decodeUnsafe):
    S with type a = Codec.t and type t = Set.t<Codec.encoded>
)

module Make = (Serializable: Serializable.S): (S with type a = Serializable.t) => unpack(
  makeWithSerializable(~toString=Serializable.toString, ~fromString=Serializable.fromString):
    S with type a = Serializable.t and type t = Set.t<string>
)

module Value = {
  module Int = MakeWithPrimitive({
    type t = int
  })

  module String = MakeWithPrimitive({
    type t = string
  })

  module Float = MakeWithPrimitive({
    type t = float
  })

  module BigInt = MakeWithPrimitive({
    type t = BigInt.t
  })

  module Symbol = MakeWithPrimitive({
    type t = Symbol.t
  })

  module Array = {
    module Make = (A: JSONSerializable.S) => Make(Serializable.MakeArray(A))

    module Int = Make(JSONSerializable.Int)
    module String = Make(JSONSerializable.String)
    module Float = Make(JSONSerializable.Float)
  }

  module Tuple2 = {
    module IntString = Make(Serializable.Tuple2IntString)
    module StringInt = Make(Serializable.Tuple2StringInt)
    module IntInt = MakeWithCodec(Serializable.CodecIntInt)

    module Make = (A: JSONSerializable.S, B: JSONSerializable.S) => Make(
      Serializable.MakeTuple2(A, B),
    )

    module FloatFloat = Make(JSONSerializable.Float, JSONSerializable.Float)
  }

  module Tuple3 = {
    module IntIntInt = Make(Serializable.Tuple3IntIntInt)

    module Make = (A: JSONSerializable.S, B: JSONSerializable.S, C: JSONSerializable.S) => Make(
      Serializable.MakeTuple3(A, B, C),
    )

    module FloatFloatFloat = Make(
      JSONSerializable.Float,
      JSONSerializable.Float,
      JSONSerializable.Float,
    )
  }
}
