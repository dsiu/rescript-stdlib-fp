module JSONSerializable = Stdlib__JSONSerializable

module type S = {
  type t
  let toString: t => string
  let fromString: string => option<t>
  let fromStringUnsafe: string => t
}

module type Codec = {
  type t
  type encoded
  let encode: t => encoded
  let decodeUnsafe: encoded => t
}

let parseJson = str =>
  try {
    Some(JSON.parseExn(str))
  } catch {
  | _ => None
  }

let parseIntStrict = s =>
  switch Int.fromString(s) {
  | Some(n) if Int.toString(n) == s => Some(n)
  | _ => None
  }

module MakeArray = (A: JSONSerializable.S): (S with type t = array<A.t>) => {
  type t = array<A.t>

  let toString = arr => arr->Array.map(A.jsonEncode)->JSON.Encode.array->JSON.stringify

  let fromString = str => {
    str
    ->parseJson
    ->Option.flatMap(JSON.Decode.array)
    ->Option.flatMap(arr => {
      let decoded = arr->Array.filterMap(A.jsonDecode)
      Array.length(decoded) == Array.length(arr) ? Some(decoded) : None
    })
  }

  let fromStringUnsafe = str => str->fromString->Option.getExn
}

module MakeTuple2 = (A: JSONSerializable.S, B: JSONSerializable.S): (
  S with type t = (A.t, B.t)
) => {
  type t = (A.t, B.t)

  let toString = ((a, b)) => [a->A.jsonEncode, b->B.jsonEncode]->JSON.Encode.array->JSON.stringify

  let fromString = str => {
    str
    ->parseJson
    ->Option.flatMap(JSON.Decode.array)
    ->Option.flatMap(arr =>
      switch arr {
      | [x, y] =>
        switch (A.jsonDecode(x), B.jsonDecode(y)) {
        | (Some(a), Some(b)) => Some((a, b))
        | _ => None
        }
      | _ => None
      }
    )
  }

  let fromStringUnsafe = str => str->fromString->Option.getExn
}

module MakeTuple3 = (A: JSONSerializable.S, B: JSONSerializable.S, C: JSONSerializable.S): (
  S with type t = (A.t, B.t, C.t)
) => {
  type t = (A.t, B.t, C.t)

  let toString = ((a, b, c)) =>
    [a->A.jsonEncode, b->B.jsonEncode, c->C.jsonEncode]->JSON.Encode.array->JSON.stringify

  let fromString = str => {
    str
    ->parseJson
    ->Option.flatMap(JSON.Decode.array)
    ->Option.flatMap(arr =>
      switch arr {
      | [x, y, z] =>
        switch (A.jsonDecode(x), B.jsonDecode(y), C.jsonDecode(z)) {
        | (Some(a), Some(b), Some(c)) => Some((a, b, c))
        | _ => None
        }
      | _ => None
      }
    )
  }

  let fromStringUnsafe = str => str->fromString->Option.getExn
}

module CodecIntInt: Codec with type t = (int, int) and type encoded = BigInt.t = {
  type t = (int, int)
  type encoded = BigInt.t

  let low32Mask = 4294967295n

  let encode = ((a, b)) =>
    BigInt.bitwiseOr(
      BigInt.shiftLeft(BigInt.fromInt(a), 32n),
      BigInt.bitwiseAnd(BigInt.fromInt(b), low32Mask),
    )

  let decodeUnsafe = k => (
    Float.toInt(BigInt.toFloat(BigInt.shiftRight(k, 32n))),
    Float.toInt(BigInt.toFloat(BigInt.bitwiseAnd(k, low32Mask))),
  )
}

module Tuple2IntString: S with type t = (int, string) = {
  type t = (int, string)

  let toString = ((a, b)) => `${Int.toString(a)}:${b}`

  let fromString = str => {
    let idx = String.indexOf(str, ":")
    if idx < 0 {
      None
    } else {
      str
      ->String.slice(~start=0, ~end=idx)
      ->parseIntStrict
      ->Option.map(a => (a, String.slice(str, ~start=idx + 1)))
    }
  }

  let fromStringUnsafe = str => {
    let idx = String.indexOf(str, ":")
    (
      str->String.slice(~start=0, ~end=idx)->Int.fromString->Option.getExn,
      String.slice(str, ~start=idx + 1),
    )
  }
}

module Tuple2StringInt: S with type t = (string, int) = {
  type t = (string, int)

  let toString = ((a, b)) => `${a}:${Int.toString(b)}`

  let fromString = str => {
    let idx = String.lastIndexOf(str, ":")
    if idx < 0 {
      None
    } else {
      str
      ->String.slice(~start=idx + 1)
      ->parseIntStrict
      ->Option.map(b => (String.slice(str, ~start=0, ~end=idx), b))
    }
  }

  let fromStringUnsafe = str => {
    let idx = String.lastIndexOf(str, ":")
    (
      String.slice(str, ~start=0, ~end=idx),
      str->String.slice(~start=idx + 1)->Int.fromString->Option.getExn,
    )
  }
}

module Tuple3IntIntInt: S with type t = (int, int, int) = {
  type t = (int, int, int)

  let toString = ((a, b, c)) => `${Int.toString(a)},${Int.toString(b)},${Int.toString(c)}`

  let fromString = str => {
    let i1 = String.indexOf(str, ",")
    if i1 < 0 {
      None
    } else {
      let i2 = String.indexOfFrom(str, ",", i1 + 1)
      if i2 < 0 {
        None
      } else {
        switch (
          str->String.slice(~start=0, ~end=i1)->parseIntStrict,
          str->String.slice(~start=i1 + 1, ~end=i2)->parseIntStrict,
          str->String.slice(~start=i2 + 1)->parseIntStrict,
        ) {
        | (Some(a), Some(b), Some(c)) => Some((a, b, c))
        | _ => None
        }
      }
    }
  }

  let fromStringUnsafe = str => {
    let i1 = String.indexOf(str, ",")
    let i2 = String.indexOfFrom(str, ",", i1 + 1)
    (
      str->String.slice(~start=0, ~end=i1)->Int.fromString->Option.getExn,
      str->String.slice(~start=i1 + 1, ~end=i2)->Int.fromString->Option.getExn,
      str->String.slice(~start=i2 + 1)->Int.fromString->Option.getExn,
    )
  }
}

module String = {
  type t = string
  let toString = s => s
  let fromString = s => Some(s)
  let fromStringUnsafe = s => s
}

module Int = {
  type t = int
  let toString = n => Int.toString(n)
  let fromString = s => Int.fromString(s)
  let fromStringUnsafe = s => s->Int.fromString->Option.getExn
}

module Float = {
  type t = float
  let toString = n => Float.toString(n)
  let fromString = s =>
    switch s {
    | "NaN" => Some(Float.Constants.nan)
    | _ => Float.fromString(s)
    }
  let fromStringUnsafe = s => s->fromString->Option.getExn
}

module BigInt = {
  type t = BigInt.t
  let toString = n => BigInt.toString(n)
  let fromString = BigInt.fromString
  let fromStringUnsafe = BigInt.fromStringExn
}
