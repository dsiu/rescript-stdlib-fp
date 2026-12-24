module StdInt = Int
module StdBigInt = BigInt

include Math

//
// [dsiu] my math utils
//
let gcd = (a: int, b: int): int => {
  let rec loop = (a, b) => {
    switch a {
    | 0 => b
    | _ => loop(mod(b, a), a)
    }
  }
  let res = loop(a, b)
  switch res {
  | r if r == StdInt.Constants.minValue =>
    JsError.throwWithMessage("Math.gcd: 32-bit integer overflow")
  | r if r < 0 => -r
  | r => r
  }
}

let lcm = (a: int, b: int): int => {
  switch (a, b) {
  | (0, _) | (_, 0) => 0
  | _ => {
      let g = gcd(a, b)
      let mag = Math.abs(StdInt.toFloat(a / g) *. StdInt.toFloat(b))
      if mag > StdInt.toFloat(StdInt.Constants.maxValue) {
        JsError.throwWithMessage("Math.lcm: 32-bit integer overflow")
      } else {
        Float.toInt(mag)
      }
    }
  }
}

module BigInt = {
  let gcd: (bigint, bigint) => bigint = (a, b) => {
    open! StdBigInt
    let rec loop = (a, b) => {
      switch a {
      | 0n => b
      | _ => loop(mod(b, a), a)
      }
    }
    let res = loop(a, b)
    res < 0n ? -res : res
  }

  let lcm: (bigint, bigint) => bigint = (a, b) => {
    open! StdBigInt
    switch (a, b) {
    | (0n, _) | (_, 0n) => 0n
    | _ => {
        let res = a / gcd(a, b) * b
        res < 0n ? -res : res
      }
    }
  }

  let max: (bigint, bigint) => bigint = (a, b) => a > b ? a : b
  let min: (bigint, bigint) => bigint = (a, b) => a < b ? a : b
}
