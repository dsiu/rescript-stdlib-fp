module type S = {
  type key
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

module MakeWithPrimitive: (T: {type t}) => S with type key = T.t

module MakeWithCodec: (Codec: Stdlib__Serializable.Codec) => S with type key = Codec.t

module Make: (Serializable: Stdlib__Serializable.S) => S with type key = Serializable.t

module Key: {
  module Int: S with type key = int
  module String: S with type key = string
  module Float: S with type key = float
  module BigInt: S with type key = BigInt.t
  module Symbol: S with type key = Symbol.t

  module Array: {
    module Make: (A: Stdlib__JSONSerializable.S) => S with type key = array<A.t>

    module Int: S with type key = array<int>
    module String: S with type key = array<string>
    module Float: S with type key = array<float>
  }

  module Tuple2: {
    module IntString: S with type key = (int, string)
    module StringInt: S with type key = (string, int)
    module IntInt: S with type key = (int, int)

    module Make: (
      A: Stdlib__JSONSerializable.S,
      B: Stdlib__JSONSerializable.S,
    ) => S with type key = (A.t, B.t)

    module FloatFloat: S with type key = (float, float)
  }

  module Tuple3: {
    module IntIntInt: S with type key = (int, int, int)

    module Make: (
      A: Stdlib__JSONSerializable.S,
      B: Stdlib__JSONSerializable.S,
      C: Stdlib__JSONSerializable.S,
    ) => S with type key = (A.t, B.t, C.t)

    module FloatFloatFloat: S with type key = (float, float, float)
  }
}
