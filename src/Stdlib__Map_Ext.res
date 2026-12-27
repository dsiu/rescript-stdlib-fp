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

module Primitive = {
  let make = () => Map.make()

  let fromArray = arr => Map.fromArray(arr)
  let fromIterator = iter => Map.fromIterator(iter)

  let size = m => Map.size(m)
  let isEmpty = Map.isEmpty
  let clear = m => Map.clear(m)

  let forEach = (m, f) => Map.forEach(m, f)
  let forEachWithKey = (m, f) => Map.forEachWithKey(m, f)

  let get = (m, k) => Map.get(m, k)
  let has = (m, k) => Map.has(m, k)
  let set = (m, k, v) => Map.set(m, k, v)
  let delete = (m, k) => Map.delete(m, k)

  let keys = m => Map.keys(m)
  let values = m => Map.values(m)
  let entries = m => Map.entries(m)

  let ignore = m => Map.ignore(m)
}

module type SImpl = {
  type key
  type encoded
  include S with type key := key and type t<'v> := Map.t<encoded, 'v>
}

let makePrimitive = (type k, ()): module(SImpl with type key = k and type encoded = k) => {
  module M = {
    type key = k
    type encoded = k
    include Primitive
  }
  module(M)
}

let makeWithCodec = (type k e, ~encode: k => e, ~decodeUnsafe: e => k): module(SImpl with
  type key = k
  and type encoded = e
) => {
  module M = {
    type key = k
    type encoded = e

    let make = Primitive.make

    let fromArray = arr => {
      let m = Map.make()
      arr->Array.forEach(((k, v)) => Map.set(m, encode(k), v))
      m
    }

    let fromIterator = iter => {
      let m = Map.make()
      iter->Iterator.forEach(((k, v)) => Map.set(m, encode(k), v))
      m
    }

    let size = Primitive.size
    let isEmpty = Primitive.isEmpty
    let clear = Primitive.clear

    let forEach = Primitive.forEach
    let forEachWithKey = (t, f) => Map.forEachWithKey(t, (v, k) => f(v, decodeUnsafe(k)))

    let get = (t, k) => Map.get(t, encode(k))
    let has = (t, k) => Map.has(t, encode(k))
    let set = (t, k, v) => Map.set(t, encode(k), v)
    let delete = (t, k) => Map.delete(t, encode(k))

    let keys = t => t->Map.keys->Iterator.map(decodeUnsafe)

    let values = Primitive.values

    let entries = t =>
      t
      ->Map.entries
      ->Iterator.map(((k, v)) => (decodeUnsafe(k), v))

    let ignore = Primitive.ignore
  }
  module(M)
}

let makeWithSerializable = (
  type k,
  ~toString: k => string,
  ~fromString: string => option<k>,
): module(SImpl with type key = k and type encoded = string) =>
  makeWithCodec(~encode=toString, ~decodeUnsafe=s => s->fromString->Option.getExn)

module MakeWithPrimitive = (T: T): (S with type key = T.t) => {
  type t<'v> = Map.t<T.t, 'v>
  include unpack(makePrimitive(): SImpl with type key = T.t and type encoded = T.t)
}

module MakeWithCodec = (Codec: Serializable.Codec): (S with type key = Codec.t) => {
  type t<'v> = Map.t<Codec.encoded, 'v>
  include unpack(
    makeWithCodec(~encode=Codec.encode, ~decodeUnsafe=Codec.decodeUnsafe):
      SImpl with type key = Codec.t and type encoded = Codec.encoded
  )
}

module Make = (Serializable: Serializable.S): (S with type key = Serializable.t) => {
  type t<'v> = Map.t<string, 'v>
  include unpack(
    makeWithSerializable(~toString=Serializable.toString, ~fromString=Serializable.fromString):
      SImpl with type key = Serializable.t and type encoded = string
  )
}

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
