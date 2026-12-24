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

module MakeWithPrimitive: (T: {type t}) => S with type a = T.t

module MakeWithCodec: (Codec: Stdlib__Serializable.Codec) => S with type a = Codec.t

module Make: (Serializable: Stdlib__Serializable.S) => S with type a = Serializable.t

module Value: {
  module Int: S with type a = int
  module String: S with type a = string
  module Float: S with type a = float
  module BigInt: S with type a = BigInt.t
  module Symbol: S with type a = Symbol.t

  module Array: {
    module Make: (A: Stdlib__JSONSerializable.S) => S with type a = array<A.t>

    module Int: S with type a = array<int>
    module String: S with type a = array<string>
    module Float: S with type a = array<float>
  }

  module Tuple2: {
    module IntString: S with type a = (int, string)
    module StringInt: S with type a = (string, int)
    module IntInt: S with type a = (int, int)

    module Make: (
      A: Stdlib__JSONSerializable.S,
      B: Stdlib__JSONSerializable.S,
    ) => S with type a = (A.t, B.t)

    module FloatFloat: S with type a = (float, float)
  }

  module Tuple3: {
    module IntIntInt: S with type a = (int, int, int)

    module Make: (
      A: Stdlib__JSONSerializable.S,
      B: Stdlib__JSONSerializable.S,
      C: Stdlib__JSONSerializable.S,
    ) => S with type a = (A.t, B.t, C.t)

    module FloatFloatFloat: S with type a = (float, float, float)
  }
}
