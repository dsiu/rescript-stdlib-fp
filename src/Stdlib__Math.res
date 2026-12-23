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
  res < 0 ? -res : res
}

let lcm = (a: int, b: int): int => {
  switch (a, b) {
  | (0, _) | (_, 0) => 0
  | _ => {
      let res = a / gcd(a, b) * b
      res < 0 ? -res : res
    }
  }
}

module BigInt = {
  module BigInt = BigInt

  let gcd: (bigint, bigint) => bigint = (a, b) => {
    open! BigInt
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
    open! BigInt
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
