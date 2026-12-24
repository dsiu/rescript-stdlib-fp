module type S = {
  type t
  let jsonEncode: t => JSON.t
  let jsonDecode: JSON.t => option<t>
}

// ref: https://forum.rescript-lang.org/t/difficulties-with-functors-and-abstract-types/6007/2?u=dsiu
// do NOT need to annotate the type here with type S since modules are structurally typed. using
// module type annotation will REMOVE information
module Int = {
  type t = int
  let jsonEncode = JSON.Encode.int
  let jsonDecode = j =>
    switch j {
    | JSON.Number(f) if Float.isFinite(f) =>
      let n = Float.toInt(f)
      Int.toFloat(n) == f ? Some(n) : None
    | _ => None
    }
}

module String = {
  type t = string
  let jsonEncode = JSON.Encode.string
  let jsonDecode = j => j->JSON.Decode.string
}

module Bool = {
  type t = bool
  let jsonEncode = JSON.Encode.bool
  let jsonDecode = j => j->JSON.Decode.bool
}

module Float = {
  type t = float
  let jsonEncode = f =>
    if Float.isFinite(f) {
      JSON.Encode.float(f)
    } else if Float.isNaN(f) {
      JSON.Encode.string("NaN")
    } else if f > 0.0 {
      JSON.Encode.string("Infinity")
    } else {
      JSON.Encode.string("-Infinity")
    }

  let jsonDecode = j =>
    switch j {
    | JSON.Number(f) => Some(f)
    | JSON.String("NaN") => Some(Float.Constants.nan)
    | JSON.String("Infinity") => Some(Float.Constants.positiveInfinity)
    | JSON.String("-Infinity") => Some(Float.Constants.negativeInfinity)
    | _ => None
    }
}
