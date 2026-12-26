module Serializable = Stdlib__Serializable
module JSONSerializable = Stdlib__JSONSerializable

module type S = {
  type key

  // these types are from Core__Map
  type t<'v>
  let make: unit => t<'v>

  let fromArray: array<(key, 'v)> => t<'v>
  let fromIterator: Iterator.t<(key, 'v)> => t<'v>

  let size: t<'v> => int
  let isEmpty: t<'v> => bool
  let clear: t<'v> => unit

  let forEach: (t<'v>, 'v => unit) => unit
  let forEachWithKey: (t<'v>, ('v, key) => unit) => unit

  let get: (t<'v>, key) => option<'v>
  let has: (t<'v>, key) => bool
  let set: (t<'v>, key, 'v) => unit
  let delete: (t<'v>, key) => bool

  let keys: t<'v> => Iterator.t<key>
  let values: t<'v> => Iterator.t<'v>
  let entries: t<'v> => Iterator.t<(key, 'v)>

  let ignore: t<'v> => unit
}

module type T = {
  type t
}

module MakeWithPrimitive = (T: T): (S with type key = T.t) => {
  type key = T.t

  type t<'v> = Map.t<key, 'v>

  let make = Map.make

  let fromArray = Map.fromArray
  let fromIterator = Map.fromIterator

  let size = Map.size
  let isEmpty = Map.isEmpty
  let clear = Map.clear

  let forEach = Map.forEach
  let forEachWithKey = Map.forEachWithKey

  let get = Map.get
  let has = Map.has
  let set = Map.set
  let delete = Map.delete

  let keys = Map.keys
  let values = Map.values
  let entries = Map.entries

  let ignore = Map.ignore
}

module MakeWithCodec = (Codec: Serializable.Codec): (S with type key = Codec.t) => {
  type key = Codec.t

  type t<'v> = Map.t<Codec.encoded, 'v>

  let make: unit => t<'v> = Map.make

  let fromArray = arr => {
    let m = Map.make()
    arr->Array.forEach(((k, v)) => Map.set(m, Codec.encode(k), v))
    m
  }

  let fromIterator = iter => {
    let m = Map.make()
    iter->Iterator.forEach(((k, v)) => Map.set(m, Codec.encode(k), v))
    m
  }

  let size: t<'v> => int = Map.size
  let isEmpty = Map.isEmpty
  let clear: t<'v> => unit = Map.clear

  let forEach: (t<'v>, 'v => unit) => unit = Map.forEach
  let forEachWithKey: (t<'v>, ('v, key) => unit) => unit = (t, f) =>
    Map.forEachWithKey(t, (v, k) => f(v, Codec.decodeUnsafe(k)))

  let get = (t, k) => Map.get(t, Codec.encode(k))
  let has = (t, k) => Map.has(t, Codec.encode(k))
  let set = (t, k, v) => Map.set(t, Codec.encode(k), v)
  let delete = (t, k) => Map.delete(t, Codec.encode(k))

  let keys = t => t->Map.keys->Iterator.map(Codec.decodeUnsafe)

  let values = Map.values

  let entries = t =>
    t
    ->Map.entries
    ->Iterator.map(((k, v)) => (Codec.decodeUnsafe(k), v))

  let ignore = Map.ignore
}

module Make = (Serializable: Serializable.S): (S with type key = Serializable.t) =>
  MakeWithCodec({
    type t = Serializable.t
    type encoded = string
    let encode = Serializable.toString
    let decodeUnsafe = s => s->Serializable.fromString->Option.getExn
  })

module Key = {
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
