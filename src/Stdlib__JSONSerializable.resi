/**
  Module type for values that can be encoded to and decoded from `JSON.t`.
*/
module type S = {
  type t

  /**
    `jsonEncode(value)` encodes `value` into a `JSON.t` representation.
  */
  let jsonEncode: t => JSON.t

  /**
    `jsonDecode(json)` attempts to decode a `JSON.t` value into `Some(value)`, returning `None` on mismatch.
  */
  let jsonDecode: JSON.t => option<t>
}

module Int: S with type t = int

module String: S with type t = string

module Bool: S with type t = bool

module Float: S with type t = float
