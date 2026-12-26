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

module MakeWithPrimitive = (T: T): (S with type a = T.t) => {
  type a = T.t
  type t = Set.t<a>

  let make = Set.make

  let fromArray = Set.fromArray
  let fromIterator = Set.fromIterator

  let size = Set.size
  let isEmpty = Set.isEmpty
  let clear = Set.clear

  let add = Set.add
  let delete = Set.delete
  let has = Set.has

  let forEach = Set.forEach

  let values = Set.values

  let difference = Set.difference
  let intersection = Set.intersection
  let union = Set.union
  let symmetricDifference = Set.symmetricDifference
  let isSubsetOf = Set.isSubsetOf
  let isSupersetOf = Set.isSupersetOf
  let isDisjointFrom = Set.isDisjointFrom

  let toArray = Set.toArray
  let ignore = Set.ignore
}

module MakeWithCodec = (Codec: Serializable.Codec): (S with type a = Codec.t) => {
  type a = Codec.t
  type t = Set.t<Codec.encoded>

  let make: unit => t = Set.make

  let fromArray = arr => {
    let s = Set.make()
    arr->Array.forEach(a => Set.add(s, Codec.encode(a)))
    s
  }

  let fromIterator = iter => {
    let s = Set.make()
    iter->Iterator.forEach(a => Set.add(s, Codec.encode(a)))
    s
  }

  let size = Set.size
  let isEmpty = Set.isEmpty
  let clear = Set.clear

  let add = (t, a) => t->Set.add(Codec.encode(a))
  let delete = (t, a) => t->Set.delete(Codec.encode(a))
  let has = (t, a) => t->Set.has(Codec.encode(a))

  let forEach = (t, f) => t->Set.forEach(a => f(Codec.decodeUnsafe(a)))

  let values = t => t->Set.values->Iterator.map(Codec.decodeUnsafe)

  let difference = Set.difference
  let intersection = Set.intersection
  let union = Set.union
  let symmetricDifference = Set.symmetricDifference
  let isSubsetOf = Set.isSubsetOf
  let isSupersetOf = Set.isSupersetOf
  let isDisjointFrom = Set.isDisjointFrom

  let toArray = t => t->Set.toArray->Array.map(Codec.decodeUnsafe)
  let ignore = Set.ignore
}

module Make = (Serializable: Serializable.S): (S with type a = Serializable.t) =>
  MakeWithCodec({
    type t = Serializable.t
    type encoded = string
    let encode = Serializable.toString
    let decodeUnsafe = s => s->Serializable.fromString->Option.getExn
  })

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
