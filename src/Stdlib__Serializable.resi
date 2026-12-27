/**
  Module type for values that can be serialized to and deserialized from `string`.
*/
module type S = {
  type t

  /**
    `toString(value)` serializes `value` into a `string`.
  */
  let toString: t => string

  /**
    `fromString(str)` attempts to deserialize `str` into `Some(value)`, returning `None` if invalid.
  */
  let fromString: string => option<t>
}

/**
  Module type for bidirectional encoding between `t` and a JS-compatible `encoded` representation.
*/
module type Codec = {
  type t
  type encoded

  /**
    `encode(value)` converts `value` into its `encoded` representation.
  */
  let encode: t => encoded

  /**
    `decodeUnsafe(encoded)` converts an `encoded` value produced by `encode` back into `t`.
  */
  let decodeUnsafe: encoded => t
}

module MakeArray: (A: Stdlib__JSONSerializable.S) => (S with type t = array<A.t>)

module MakeTuple2: (A: Stdlib__JSONSerializable.S, B: Stdlib__JSONSerializable.S) =>
(S with type t = (A.t, B.t))

module MakeTuple3: (
  A: Stdlib__JSONSerializable.S,
  B: Stdlib__JSONSerializable.S,
  C: Stdlib__JSONSerializable.S,
) => (S with type t = (A.t, B.t, C.t))

module CodecIntInt: Codec with type t = (int, int) and type encoded = BigInt.t

module Tuple2IntString: S with type t = (int, string)

module Tuple2StringInt: S with type t = (string, int)

module Tuple3IntIntInt: S with type t = (int, int, int)

module String: S with type t = string

module Int: S with type t = int

module Float: S with type t = float

module BigInt: S with type t = BigInt.t
