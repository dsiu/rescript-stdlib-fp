module JSONSerializable = Stdlib__JSONSerializable

module type S = {
  type t
  let toString: t => string
  let fromString: string => option<t>
  let fromStringUnsafe: string => t
}

let parseJson = str =>
  try {
    Some(JSON.parseExn(str))
  } catch {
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
  let fromString = Float.fromString
  let fromStringUnsafe = s => s->Float.fromString->Option.getExn
}

module BigInt = {
  type t = BigInt.t
  let toString = n => BigInt.toString(n)
  let fromString = BigInt.fromString
  let fromStringUnsafe = BigInt.fromStringExn
}
