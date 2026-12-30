open StdlibFp
open Jest
open Expect

type lawResult<'a> =
  | Pass
  | Fail('a)

let checkAll = (samples: array<'a>, pred: 'a => bool): lawResult<'a> => {
  let len = Array.length(samples)
  let rec loop = i =>
    if i >= len {
      Pass
    } else {
      let sample = Array.getUnsafe(samples, i)
      if pred(sample) {
        loop(i + 1)
      } else {
        Fail(sample)
      }
    }
  loop(0)
}

module Rng = {
  type t = int
  type gen<'a> = t => ('a, t)

  let make = (seed: int): t => seed == 0 ? 1 : seed

  let next: gen<int> = state => {
    let x = state->Int.bitwiseXor(state->Int.shiftLeft(13))
    let x = x->Int.bitwiseXor(x->Int.shiftRightUnsigned(17))
    let x = x->Int.bitwiseXor(x->Int.shiftLeft(5))
    (x, x)
  }

  let int: gen<int> = next

  let intRange = (min: int, max: int): gen<int> =>
    state => {
      let (raw, s) = next(state)
      let span = max - min + 1
      let offset = mod(raw->Int.bitwiseAnd(0x7fffffff), span)
      (min + offset, s)
    }

  let bool: gen<bool> = state => {
    let (raw, s) = next(state)
    (raw->Int.bitwiseAnd(1) == 0, s)
  }

  let finiteFloat: gen<float> = state => {
    let (mantissa, s1) = intRange(-1_000_000, 1_000_000)(state)
    let (scaleIdx, s2) = intRange(0, 5)(s1)
    let scale = switch scaleIdx {
    | 0 => 1.0
    | 1 => 0.1
    | 2 => 0.001
    | 3 => 100.0
    | 4 => 1e-6
    | _ => 1e6
    }
    (Int.toFloat(mantissa) *. scale, s2)
  }

  let charPool = [
    "a",
    "b",
    "z",
    "0",
    "9",
    " ",
    "\t",
    "\n",
    ":",
    ",",
    "\"",
    "\\",
    "-",
    "λ",
    "é",
    "日",
    "🚀",
  ]

  let string: gen<string> = state => {
    let (len, s1) = intRange(0, 12)(state)
    let poolLen = Array.length(charPool)
    let rec loop = (i, acc, st) =>
      if i >= len {
        (acc, st)
      } else {
        let (idx, st2) = intRange(0, poolLen - 1)(st)
        loop(i + 1, acc ++ Array.getUnsafe(charPool, idx), st2)
      }
    loop(0, "", s1)
  }

  let bigInt: gen<bigint> = state => {
    let (chunks, s1) = intRange(1, 3)(state)
    let (neg, s2) = bool(s1)
    let rec loop = (i, acc, st) =>
      if i >= chunks {
        (acc, st)
      } else {
        let (w, st2) = next(st)
        let unsigned = BigInt.bitwiseAnd(BigInt.fromInt(w), 4294967295n)
        let combined = BigInt.bitwiseOr(BigInt.shiftLeft(acc, 32n), unsigned)
        loop(i + 1, combined, st2)
      }
    let (mag, s3) = loop(0, 0n, s2)
    (neg ? BigInt.sub(0n, mag) : mag, s3)
  }

  let array = (genElem: gen<'a>, ~maxLen=8): gen<array<'a>> =>
    state => {
      let (len, s1) = intRange(0, maxLen)(state)
      let rec loop = (i, acc, st) =>
        if i >= len {
          (acc, st)
        } else {
          let (v, st2) = genElem(st)
          loop(i + 1, Array.concat(acc, [v]), st2)
        }
      loop(0, [], s1)
    }

  let list = (genElem: gen<'a>, ~maxLen=8): gen<list<'a>> =>
    state => {
      let (arr, s1) = array(genElem, ~maxLen)(state)
      (List.fromArray(arr), s1)
    }

  let option = (genElem: gen<'a>): gen<option<'a>> =>
    state => {
      let (tag, s1) = intRange(0, 3)(state)
      if tag == 0 {
        (None, s1)
      } else {
        let (v, s2) = genElem(s1)
        (Some(v), s2)
      }
    }

  let result = (genOk: gen<'a>, genErr: gen<'e>): gen<result<'a, 'e>> =>
    state => {
      let (isOk, s1) = bool(state)
      if isOk {
        let (v, s2) = genOk(s1)
        (Ok(v), s2)
      } else {
        let (e, s2) = genErr(s1)
        (Error(e), s2)
      }
    }

  let tuple2 = (genA: gen<'a>, genB: gen<'b>): gen<('a, 'b)> =>
    state => {
      let (a, s1) = genA(state)
      let (b, s2) = genB(s1)
      ((a, b), s2)
    }

  let tuple3 = (genA: gen<'a>, genB: gen<'b>, genC: gen<'c>): gen<('a, 'b, 'c)> =>
    state => {
      let (a, s1) = genA(state)
      let (b, s2) = genB(s1)
      let (c, s3) = genC(s2)
      ((a, b, c), s3)
    }

  let tuple4 = (genA: gen<'a>, genB: gen<'b>, genC: gen<'c>, genD: gen<'d>): gen<(
    'a,
    'b,
    'c,
    'd,
  )> =>
    state => {
      let (a, s1) = genA(state)
      let (b, s2) = genB(s1)
      let (c, s3) = genC(s2)
      let (d, s4) = genD(s3)
      ((a, b, c, d), s4)
    }

  let ordering: gen<Ordering.t> = state => {
    let (k, s1) = intRange(0, 2)(state)
    let ord = switch k {
    | 0 => Ordering.less
    | 1 => Ordering.equal
    | _ => Ordering.greater
    }
    (ord, s1)
  }

  let sample = (gen: gen<'a>, ~seed: int, ~count: int, ~corpus: array<'a>=[]): array<'a> => {
    let rec loop = (i, acc, st) =>
      if i >= count {
        acc
      } else {
        let (v, st2) = gen(st)
        loop(i + 1, Array.concat(acc, [v]), st2)
      }
    loop(0, corpus, make(seed))
  }
}

let smallInt = Rng.intRange(-1000, 1000)
let smallIntCorpus = [0, 1, -1, 2, -2, 42, -42, 1000, -1000]
let fullIntCorpus = [0, 1, -1, 2, -2, 42, -42, Int.Constants.minValue, Int.Constants.maxValue]
let finiteFloatCorpus = [
  0.0,
  -0.0,
  1.0,
  -1.0,
  0.5,
  -0.5,
  3.141592653589793,
  -1e-12,
  1e12,
  -1e100,
  1e100,
]
let allFloatCorpus = Array.concat(
  finiteFloatCorpus,
  [Float.Constants.nan, Float.Constants.positiveInfinity, Float.Constants.negativeInfinity],
)
let stringCorpus = [
  "",
  " ",
  "  \t\n ",
  ":",
  "::",
  "a:b:c",
  ":leading",
  "trailing:",
  ",",
  "1,2,3",
  "\"quoted\"",
  "back\\slash",
  "λ",
  "日本語",
  "🚀:✨",
]
let bigIntCorpus = [
  0n,
  1n,
  -1n,
  42n,
  -42n,
  9007199254740993n,
  -9007199254740993n,
  123456789012345678901234567890n,
  -123456789012345678901234567890n,
]

let floatEq = (a: float, b: float): bool =>
  if Float.isNaN(a) {
    Float.isNaN(b)
  } else {
    a == b
  }

describe("Functor laws", () => {
  let g = (x: int): string => Int.toString(x * 3 + 1)
  let f = (s: string): int => String.length(s) * 2 - 5

  describe("Option", () => {
    let samples = Rng.sample(
      Rng.option(smallInt),
      ~seed=101,
      ~count=80,
      ~corpus=[None, Some(0), Some(-1), Some(42)],
    )

    test(
      "identity: map(id) == id",
      () => {
        expect(checkAll(samples, opt => opt->Option.map(Function.id) == opt))->toEqual(Pass)
      },
    )

    test(
      "composition: map(compose(f, g)) == compose(map(f), map(g))",
      () => {
        expect(
          checkAll(
            samples,
            opt => opt->Option.map(Function.compose(f, g)) == opt->Option.map(g)->Option.map(f),
          ),
        )->toEqual(Pass)
      },
    )
  })

  describe("Result", () => {
    let samples = Rng.sample(
      Rng.result(smallInt, Rng.string),
      ~seed=102,
      ~count=80,
      ~corpus=[Ok(0), Ok(-1), Error(""), Error("err")],
    )

    test(
      "identity: map(id) == id",
      () => {
        expect(checkAll(samples, res => res->Result.map(Function.id) == res))->toEqual(Pass)
      },
    )

    test(
      "composition: map(compose(f, g)) == compose(map(f), map(g))",
      () => {
        expect(
          checkAll(
            samples,
            res => res->Result.map(Function.compose(f, g)) == res->Result.map(g)->Result.map(f),
          ),
        )->toEqual(Pass)
      },
    )
  })

  describe("List", () => {
    let samples = Rng.sample(
      Rng.list(smallInt, ~maxLen=8),
      ~seed=103,
      ~count=80,
      ~corpus=[list{}, list{0}, list{-1, 2, -3}],
    )

    test(
      "identity: map(id) == id",
      () => {
        expect(checkAll(samples, xs => xs->List.map(Function.id) == xs))->toEqual(Pass)
      },
    )

    test(
      "composition: map(compose(f, g)) == compose(map(f), map(g))",
      () => {
        expect(
          checkAll(
            samples,
            xs => xs->List.map(Function.compose(f, g)) == xs->List.map(g)->List.map(f),
          ),
        )->toEqual(Pass)
      },
    )
  })

  describe("Array", () => {
    let samples = Rng.sample(
      Rng.array(smallInt, ~maxLen=8),
      ~seed=104,
      ~count=80,
      ~corpus=[[], [0], [-1, 2, -3]],
    )

    test(
      "identity: map(id) == id",
      () => {
        expect(checkAll(samples, xs => xs->Array.map(Function.id) == xs))->toEqual(Pass)
      },
    )

    test(
      "composition: map(compose(f, g)) == compose(map(f), map(g))",
      () => {
        expect(
          checkAll(
            samples,
            xs => xs->Array.map(Function.compose(f, g)) == xs->Array.map(g)->Array.map(f),
          ),
        )->toEqual(Pass)
      },
    )
  })

  describe("Tuple2", () => {
    let samples = Rng.sample(
      Rng.tuple2(smallInt, smallInt),
      ~seed=105,
      ~count=80,
      ~corpus=[(0, 0), (-1, 1), (42, -99)],
    )

    test(
      "mapFirst identity",
      () => {
        expect(checkAll(samples, t => Tuple2.mapFirst(~f=Function.id, t) == t))->toEqual(Pass)
      },
    )

    test(
      "mapFirst composition",
      () => {
        expect(
          checkAll(
            samples,
            t =>
              Tuple2.mapFirst(~f=Function.compose(f, g), t) ==
                Tuple2.mapFirst(~f, Tuple2.mapFirst(~f=g, t)),
          ),
        )->toEqual(Pass)
      },
    )

    test(
      "mapSecond identity",
      () => {
        expect(checkAll(samples, t => Tuple2.mapSecond(~f=Function.id, t) == t))->toEqual(Pass)
      },
    )

    test(
      "mapSecond composition",
      () => {
        expect(
          checkAll(
            samples,
            t =>
              Tuple2.mapSecond(~f=Function.compose(f, g), t) ==
                Tuple2.mapSecond(~f, Tuple2.mapSecond(~f=g, t)),
          ),
        )->toEqual(Pass)
      },
    )
  })

  describe("Tuple3", () => {
    let samples = Rng.sample(
      Rng.tuple3(smallInt, smallInt, smallInt),
      ~seed=106,
      ~count=80,
      ~corpus=[(0, 0, 0), (-1, 0, 1)],
    )

    test(
      "mapFirst identity",
      () => {
        expect(checkAll(samples, t => Tuple3.mapFirst(~f=Function.id, t) == t))->toEqual(Pass)
      },
    )

    test(
      "mapFirst composition",
      () => {
        expect(
          checkAll(
            samples,
            t =>
              Tuple3.mapFirst(~f=Function.compose(f, g), t) ==
                Tuple3.mapFirst(~f, Tuple3.mapFirst(~f=g, t)),
          ),
        )->toEqual(Pass)
      },
    )

    test(
      "mapSecond identity",
      () => {
        expect(checkAll(samples, t => Tuple3.mapSecond(~f=Function.id, t) == t))->toEqual(Pass)
      },
    )

    test(
      "mapSecond composition",
      () => {
        expect(
          checkAll(
            samples,
            t =>
              Tuple3.mapSecond(~f=Function.compose(f, g), t) ==
                Tuple3.mapSecond(~f, Tuple3.mapSecond(~f=g, t)),
          ),
        )->toEqual(Pass)
      },
    )

    test(
      "mapThird identity",
      () => {
        expect(checkAll(samples, t => Tuple3.mapThird(~f=Function.id, t) == t))->toEqual(Pass)
      },
    )

    test(
      "mapThird composition",
      () => {
        expect(
          checkAll(
            samples,
            t =>
              Tuple3.mapThird(~f=Function.compose(f, g), t) ==
                Tuple3.mapThird(~f, Tuple3.mapThird(~f=g, t)),
          ),
        )->toEqual(Pass)
      },
    )
  })

  describe("Tuple4", () => {
    let samples = Rng.sample(
      Rng.tuple4(smallInt, smallInt, smallInt, Rng.bool),
      ~seed=107,
      ~count=80,
      ~corpus=[(0, 0, 0, false), (-1, 2, -3, true)],
    )

    test(
      "mapFirst identity",
      () => {
        expect(checkAll(samples, t => Tuple4.mapFirst(~f=Function.id, t) == t))->toEqual(Pass)
      },
    )

    test(
      "mapFirst composition",
      () => {
        expect(
          checkAll(
            samples,
            t =>
              Tuple4.mapFirst(~f=Function.compose(f, g), t) ==
                Tuple4.mapFirst(~f, Tuple4.mapFirst(~f=g, t)),
          ),
        )->toEqual(Pass)
      },
    )

    test(
      "mapSecond identity",
      () => {
        expect(checkAll(samples, t => Tuple4.mapSecond(~f=Function.id, t) == t))->toEqual(Pass)
      },
    )

    test(
      "mapSecond composition",
      () => {
        expect(
          checkAll(
            samples,
            t =>
              Tuple4.mapSecond(~f=Function.compose(f, g), t) ==
                Tuple4.mapSecond(~f, Tuple4.mapSecond(~f=g, t)),
          ),
        )->toEqual(Pass)
      },
    )

    test(
      "mapThird identity",
      () => {
        expect(checkAll(samples, t => Tuple4.mapThird(~f=Function.id, t) == t))->toEqual(Pass)
      },
    )

    test(
      "mapThird composition",
      () => {
        expect(
          checkAll(
            samples,
            t =>
              Tuple4.mapThird(~f=Function.compose(f, g), t) ==
                Tuple4.mapThird(~f, Tuple4.mapThird(~f=g, t)),
          ),
        )->toEqual(Pass)
      },
    )
  })
})

describe("Monad laws", () => {
  describe("Option", () => {
    let f = x => mod(x, 3) == 0 ? None : Some(x * 2 + 1)
    let g = x => x < 0 ? None : Some(Int.toString(x))
    let intSamples = Rng.sample(smallInt, ~seed=201, ~count=80, ~corpus=smallIntCorpus)
    let optSamples = Rng.sample(
      Rng.option(smallInt),
      ~seed=202,
      ~count=80,
      ~corpus=[None, Some(0), Some(-3), Some(5)],
    )

    test(
      "left identity",
      () => {
        expect(checkAll(intSamples, a => Some(a)->Option.flatMap(f) == f(a)))->toEqual(Pass)
      },
    )

    test(
      "right identity",
      () => {
        expect(checkAll(optSamples, m => m->Option.flatMap(x => Some(x)) == m))->toEqual(Pass)
      },
    )

    test(
      "associativity",
      () => {
        expect(
          checkAll(
            optSamples,
            m =>
              m->Option.flatMap(f)->Option.flatMap(g) ==
                m->Option.flatMap(x => f(x)->Option.flatMap(g)),
          ),
        )->toEqual(Pass)
      },
    )
  })

  describe("Result", () => {
    let f = x => mod(x, 3) == 0 ? Error("div3") : Ok(x * 2 + 1)
    let g = x => x < 0 ? Error("neg") : Ok(Int.toString(x))
    let intSamples = Rng.sample(smallInt, ~seed=203, ~count=80, ~corpus=smallIntCorpus)
    let resSamples = Rng.sample(
      Rng.result(smallInt, Rng.string),
      ~seed=204,
      ~count=80,
      ~corpus=[Ok(0), Ok(-3), Ok(5), Error(""), Error("err")],
    )

    test(
      "left identity",
      () => {
        expect(checkAll(intSamples, a => Ok(a)->Result.flatMap(f) == f(a)))->toEqual(Pass)
      },
    )

    test(
      "right identity",
      () => {
        expect(checkAll(resSamples, m => m->Result.flatMap(x => Ok(x)) == m))->toEqual(Pass)
      },
    )

    test(
      "associativity",
      () => {
        expect(
          checkAll(
            resSamples,
            m =>
              m->Result.flatMap(f)->Result.flatMap(g) ==
                m->Result.flatMap(x => f(x)->Result.flatMap(g)),
          ),
        )->toEqual(Pass)
      },
    )
  })

  describe("List", () => {
    let f = x => mod(x, 3) == 0 ? list{} : list{x, x + 1}
    let g = x => x < 0 ? list{Int.toString(x)} : list{Int.toString(x), "ok"}
    let intSamples = Rng.sample(smallInt, ~seed=205, ~count=80, ~corpus=smallIntCorpus)
    let listSamples = Rng.sample(
      Rng.list(smallInt, ~maxLen=5),
      ~seed=206,
      ~count=60,
      ~corpus=[list{}, list{0}, list{-1, 2, 3}],
    )

    test(
      "left identity",
      () => {
        expect(checkAll(intSamples, a => list{a}->List.flatMap(f) == f(a)))->toEqual(Pass)
      },
    )

    test(
      "right identity",
      () => {
        expect(checkAll(listSamples, m => m->List.flatMap(x => list{x}) == m))->toEqual(Pass)
      },
    )

    test(
      "associativity",
      () => {
        expect(
          checkAll(
            listSamples,
            m => m->List.flatMap(f)->List.flatMap(g) == m->List.flatMap(x => f(x)->List.flatMap(g)),
          ),
        )->toEqual(Pass)
      },
    )
  })

  describe("Array", () => {
    let f = x => mod(x, 3) == 0 ? [] : [x, x + 1]
    let g = x => x < 0 ? [Int.toString(x)] : [Int.toString(x), "ok"]
    let intSamples = Rng.sample(smallInt, ~seed=207, ~count=80, ~corpus=smallIntCorpus)
    let arrSamples = Rng.sample(
      Rng.array(smallInt, ~maxLen=5),
      ~seed=208,
      ~count=60,
      ~corpus=[[], [0], [-1, 2, 3]],
    )

    test(
      "left identity",
      () => {
        expect(checkAll(intSamples, a => [a]->Array.flatMap(f) == f(a)))->toEqual(Pass)
      },
    )

    test(
      "right identity",
      () => {
        expect(checkAll(arrSamples, m => m->Array.flatMap(x => [x]) == m))->toEqual(Pass)
      },
    )

    test(
      "associativity",
      () => {
        expect(
          checkAll(
            arrSamples,
            m =>
              m->Array.flatMap(f)->Array.flatMap(g) ==
                m->Array.flatMap(x => f(x)->Array.flatMap(g)),
          ),
        )->toEqual(Pass)
      },
    )
  })
})

describe("Total Order and Ordering laws", () => {
  let checkTotalOrder = (
    type a,
    name: string,
    compare: (a, a) => Ordering.t,
    gen: Rng.gen<a>,
    corpus: array<a>,
    seed: int,
  ) => {
    describe(name, () => {
      let singles = Rng.sample(gen, ~seed, ~count=80, ~corpus)
      let pairs = Rng.sample(
        Rng.tuple2(gen, gen),
        ~seed=seed + 1,
        ~count=80,
        ~corpus=Array.map(corpus, x => (x, x)),
      )
      let triples = Rng.sample(Rng.tuple3(gen, gen, gen), ~seed=seed + 2, ~count=80)

      test(
        "reflexivity",
        () => {
          expect(checkAll(singles, a => compare(a, a) == Ordering.equal))->toEqual(Pass)
        },
      )

      test(
        "antisymmetry with Ordering.invert",
        () => {
          expect(
            checkAll(pairs, ((a, b)) => compare(a, b) == Ordering.invert(compare(b, a))),
          )->toEqual(Pass)
        },
      )

      test(
        "transitivity",
        () => {
          expect(
            checkAll(
              triples,
              ((a, b, c)) => {
                let ab = compare(a, b)
                let bc = compare(b, c)
                let ac = compare(a, c)
                let weakOk =
                  !Ordering.isGreater(ab) && !Ordering.isGreater(bc)
                    ? !Ordering.isGreater(ac)
                    : true
                let strictOk =
                  Ordering.isLess(ab) && Ordering.isLess(bc) ? Ordering.isLess(ac) : true
                weakOk && strictOk
              },
            ),
          )->toEqual(Pass)
        },
      )
    })
  }

  checkTotalOrder("Int.compare", Int.compare, Rng.int, fullIntCorpus, 300)
  checkTotalOrder("Float.compare (finite)", Float.compare, Rng.finiteFloat, finiteFloatCorpus, 310)
  checkTotalOrder("String.compare", String.compare, Rng.string, stringCorpus, 320)
  checkTotalOrder("BigInt.compare", BigInt.compare, Rng.bigInt, bigIntCorpus, 330)
  checkTotalOrder(
    "Ordering (via toInt)",
    Function.on(Int.compare, Ordering.toInt),
    Rng.ordering,
    [Ordering.less, Ordering.equal, Ordering.greater],
    340,
  )

  describe("Ordering.invert and toInt/fromInt", () => {
    let allOrderings = [Ordering.less, Ordering.equal, Ordering.greater]

    test(
      "invert is an involution",
      () => {
        expect(checkAll(allOrderings, o => Ordering.invert(Ordering.invert(o)) == o))->toEqual(Pass)
      },
    )

    test(
      "fromInt(toInt(o)) == o",
      () => {
        expect(checkAll(allOrderings, o => Ordering.fromInt(Ordering.toInt(o)) == o))->toEqual(Pass)
      },
    )
  })
})

describe("Function combinator laws", () => {
  let f = x => x * 2 + 3
  let g = x => x - 5
  let h = x => x * 3 - 1
  let samples = Rng.sample(smallInt, ~seed=401, ~count=80, ~corpus=smallIntCorpus)
  let pairs = Rng.sample(
    Rng.tuple2(smallInt, smallInt),
    ~seed=402,
    ~count=80,
    ~corpus=[(0, 0), (1, -1), (10, 20)],
  )
  let stringPairs = Rng.sample(
    Rng.tuple2(Rng.string, Rng.string),
    ~seed=403,
    ~count=80,
    ~corpus=[("", ""), ("a", "bb"), ("🚀", "abc")],
  )

  describe("compose", () => {
    test(
      "left identity",
      () => {
        expect(checkAll(samples, x => Function.compose(Function.id, f)(x) == f(x)))->toEqual(Pass)
      },
    )

    test(
      "right identity",
      () => {
        expect(checkAll(samples, x => Function.compose(f, Function.id)(x) == f(x)))->toEqual(Pass)
      },
    )

    test(
      "associativity",
      () => {
        expect(
          checkAll(
            samples,
            x =>
              Function.compose(Function.compose(f, g), h)(x) ==
                Function.compose(f, Function.compose(g, h))(x),
          ),
        )->toEqual(Pass)
      },
    )
  })

  describe("andThen", () => {
    test(
      "left identity",
      () => {
        expect(checkAll(samples, x => Function.andThen(Function.id, f)(x) == f(x)))->toEqual(Pass)
      },
    )

    test(
      "right identity",
      () => {
        expect(checkAll(samples, x => Function.andThen(f, Function.id)(x) == f(x)))->toEqual(Pass)
      },
    )

    test(
      "associativity",
      () => {
        expect(
          checkAll(
            samples,
            x =>
              Function.andThen(Function.andThen(f, g), h)(x) ==
                Function.andThen(f, Function.andThen(g, h))(x),
          ),
        )->toEqual(Pass)
      },
    )

    test(
      "compose(f, g)(x) == andThen(g, f)(x)",
      () => {
        expect(
          checkAll(samples, x => Function.compose(f, g)(x) == Function.andThen(g, f)(x)),
        )->toEqual(Pass)
      },
    )
  })

  describe("flow", () => {
    test(
      "left identity",
      () => {
        expect(checkAll(samples, x => Function.flow(Function.id, f)(x) == f(x)))->toEqual(Pass)
      },
    )

    test(
      "right identity",
      () => {
        expect(checkAll(samples, x => Function.flow(f, Function.id)(x) == f(x)))->toEqual(Pass)
      },
    )

    test(
      "associativity",
      () => {
        expect(
          checkAll(
            samples,
            x =>
              Function.flow(Function.flow(f, g), h)(x) == Function.flow(f, Function.flow(g, h))(x),
          ),
        )->toEqual(Pass)
      },
    )
  })

  describe("pipe", () => {
    test(
      "left identity",
      () => {
        expect(checkAll(samples, x => Function.pipe(Function.id, f)(x) == f(x)))->toEqual(Pass)
      },
    )

    test(
      "right identity",
      () => {
        expect(checkAll(samples, x => Function.pipe(f, Function.id)(x) == f(x)))->toEqual(Pass)
      },
    )

    test(
      "associativity",
      () => {
        expect(
          checkAll(
            samples,
            x =>
              Function.pipe(Function.pipe(f, g), h)(x) == Function.pipe(f, Function.pipe(g, h))(x),
          ),
        )->toEqual(Pass)
      },
    )
  })

  describe("flip, complement, const, on", () => {
    let sub = (a, b) => a - b
    let isEven = x => mod(x, 2) == 0

    test(
      "flip(flip(f))(a, b) == f(a, b)",
      () => {
        expect(
          checkAll(pairs, ((a, b)) => Function.flip(Function.flip(sub))(a, b) == sub(a, b)),
        )->toEqual(Pass)
      },
    )

    test(
      "complement(complement(p))(x) == p(x)",
      () => {
        expect(
          checkAll(samples, x => Function.complement(Function.complement(isEven))(x) == isEven(x)),
        )->toEqual(Pass)
      },
    )

    test(
      "const(a)(b) == a",
      () => {
        expect(checkAll(pairs, ((a, b)) => Function.const(a)(b) == a))->toEqual(Pass)
      },
    )

    test(
      "on(Int.compare, proj) reflexivity",
      () => {
        let cmp = Function.on(Int.compare, String.length)
        let stringSamples = Rng.sample(Rng.string, ~seed=404, ~count=80, ~corpus=stringCorpus)
        expect(checkAll(stringSamples, s => cmp(s, s) == Ordering.equal))->toEqual(Pass)
      },
    )

    test(
      "on(Int.compare, proj) antisymmetry",
      () => {
        let cmp = Function.on(Int.compare, String.length)
        expect(checkAll(stringPairs, ((a, b)) => cmp(a, b) == Ordering.invert(cmp(b, a))))->toEqual(
          Pass,
        )
      },
    )
  })
})

module MakeSetLaws = (S: Set.S) => {
  let setEqual = (a: S.t, b: S.t): bool => S.size(a) == S.size(b) && S.isSubsetOf(a, b)

  let run = (name: string, genElem: Rng.gen<S.a>, seed: int) => {
    let genSet = state => {
      let (arr, s1) = Rng.array(genElem, ~maxLen=10)(state)
      (S.fromArray(arr), s1)
    }

    let singles = Rng.sample(genSet, ~seed, ~count=60, ~corpus=[S.make()])
    let pairs = Rng.sample(
      Rng.tuple2(genSet, genSet),
      ~seed=seed + 1,
      ~count=60,
      ~corpus=[(S.make(), S.make())],
    )
    let triples = Rng.sample(
      Rng.tuple3(genSet, genSet, genSet),
      ~seed=seed + 2,
      ~count=60,
      ~corpus=[(S.make(), S.make(), S.make())],
    )

    describe(name, () => {
      test("union commutativity", () => {
        expect(checkAll(pairs, ((a, b)) => setEqual(S.union(a, b), S.union(b, a))))->toEqual(Pass)
      })

      test("union associativity", () => {
        expect(
          checkAll(
            triples,
            ((a, b, c)) => setEqual(S.union(S.union(a, b), c), S.union(a, S.union(b, c))),
          ),
        )->toEqual(Pass)
      })

      test("union idempotence", () => {
        expect(checkAll(singles, a => setEqual(S.union(a, a), a)))->toEqual(Pass)
      })

      test("intersection commutativity", () => {
        expect(
          checkAll(pairs, ((a, b)) => setEqual(S.intersection(a, b), S.intersection(b, a))),
        )->toEqual(Pass)
      })

      test("intersection associativity", () => {
        expect(
          checkAll(
            triples,
            ((a, b, c)) =>
              setEqual(
                S.intersection(S.intersection(a, b), c),
                S.intersection(a, S.intersection(b, c)),
              ),
          ),
        )->toEqual(Pass)
      })

      test("intersection idempotence", () => {
        expect(checkAll(singles, a => setEqual(S.intersection(a, a), a)))->toEqual(Pass)
      })

      test("symmetricDifference commutativity", () => {
        expect(
          checkAll(
            pairs,
            ((a, b)) => setEqual(S.symmetricDifference(a, b), S.symmetricDifference(b, a)),
          ),
        )->toEqual(Pass)
      })

      test("symmetricDifference associativity", () => {
        expect(
          checkAll(
            triples,
            ((a, b, c)) =>
              setEqual(
                S.symmetricDifference(S.symmetricDifference(a, b), c),
                S.symmetricDifference(a, S.symmetricDifference(b, c)),
              ),
          ),
        )->toEqual(Pass)
      })

      test("symmetricDifference self-inverse", () => {
        expect(checkAll(singles, a => S.isEmpty(S.symmetricDifference(a, a))))->toEqual(Pass)
      })

      test("distributivity of intersection over union", () => {
        expect(
          checkAll(
            triples,
            ((a, b, c)) =>
              setEqual(
                S.intersection(a, S.union(b, c)),
                S.union(S.intersection(a, b), S.intersection(a, c)),
              ),
          ),
        )->toEqual(Pass)
      })

      test("subset/superset duality", () => {
        expect(checkAll(pairs, ((a, b)) => S.isSubsetOf(a, b) == S.isSupersetOf(b, a)))->toEqual(
          Pass,
        )
      })
    })
  }
}

describe("Set algebra laws", () => {
  module IntSetLaws = MakeSetLaws(Set.Value.Int)
  module Tuple2IntIntSetLaws = MakeSetLaws(Set.Value.Tuple2.IntInt)

  IntSetLaws.run("Set.Value.Int", Rng.intRange(-8, 8), 500)
  Tuple2IntIntSetLaws.run(
    "Set.Value.Tuple2.IntInt",
    Rng.tuple2(Rng.intRange(-3, 3), Rng.intRange(-3, 3)),
    510,
  )
})

describe("Math algebraic identities", () => {
  describe("Math.gcd and Math.lcm (32-bit int)", () => {
    let safeInt = Rng.intRange(-46340, 46340)
    let pairs = Rng.sample(
      Rng.tuple2(safeInt, safeInt),
      ~seed=601,
      ~count=100,
      ~corpus=[(0, 0), (0, 7), (7, 0), (-6, 9), (6, -9), (-6, -9), (46340, 46340), (-46340, 46340)],
    )
    let triples = Rng.sample(
      Rng.tuple3(safeInt, safeInt, safeInt),
      ~seed=602,
      ~count=80,
      ~corpus=[(0, 0, 0), (12, 18, 24), (-12, 18, -24)],
    )

    test(
      "gcd commutativity",
      () => {
        expect(checkAll(pairs, ((a, b)) => Math.gcd(a, b) == Math.gcd(b, a)))->toEqual(Pass)
      },
    )

    test(
      "gcd associativity",
      () => {
        expect(
          checkAll(
            triples,
            ((a, b, c)) => Math.gcd(Math.gcd(a, b), c) == Math.gcd(a, Math.gcd(b, c)),
          ),
        )->toEqual(Pass)
      },
    )

    test(
      "gcd divisibility for non-zero inputs",
      () => {
        expect(
          checkAll(
            pairs,
            ((a, b)) => {
              let g = Math.gcd(a, b)
              g == 0 ? a == 0 && b == 0 : mod(a, g) == 0 && mod(b, g) == 0
            },
          ),
        )->toEqual(Pass)
      },
    )

    test(
      "gcd(a, b) * lcm(a, b) == |a * b|",
      () => {
        expect(
          checkAll(pairs, ((a, b)) => Math.gcd(a, b) * Math.lcm(a, b) == Math.Int.abs(a * b)),
        )->toEqual(Pass)
      },
    )
  })

  describe("Math.BigInt.gcd and Math.BigInt.lcm", () => {
    let pairs = Rng.sample(
      Rng.tuple2(Rng.bigInt, Rng.bigInt),
      ~seed=603,
      ~count=100,
      ~corpus=[
        (0n, 0n),
        (0n, 7n),
        (7n, 0n),
        (-6n, 9n),
        (12000000000000000000n, 18000000000000000000n),
        (-9007199254740993n, 9007199254740994n),
      ],
    )
    let triples = Rng.sample(
      Rng.tuple3(Rng.bigInt, Rng.bigInt, Rng.bigInt),
      ~seed=604,
      ~count=80,
      ~corpus=[
        (0n, 0n, 0n),
        (12000000000000000000n, 18000000000000000000n, -24000000000000000000n),
      ],
    )

    test(
      "gcd commutativity",
      () => {
        expect(
          checkAll(pairs, ((a, b)) => Math.BigInt.gcd(a, b) == Math.BigInt.gcd(b, a)),
        )->toEqual(Pass)
      },
    )

    test(
      "gcd associativity",
      () => {
        expect(
          checkAll(
            triples,
            ((a, b, c)) =>
              Math.BigInt.gcd(Math.BigInt.gcd(a, b), c) ==
                Math.BigInt.gcd(a, Math.BigInt.gcd(b, c)),
          ),
        )->toEqual(Pass)
      },
    )

    test(
      "gcd divisibility for non-zero inputs",
      () => {
        expect(
          checkAll(
            pairs,
            ((a, b)) => {
              let g = Math.BigInt.gcd(a, b)
              g == 0n ? a == 0n && b == 0n : BigInt.mod(a, g) == 0n && BigInt.mod(b, g) == 0n
            },
          ),
        )->toEqual(Pass)
      },
    )

    test(
      "gcd(a, b) * lcm(a, b) == |a * b|",
      () => {
        expect(
          checkAll(
            pairs,
            ((a, b)) => {
              open! BigInt
              let prod = a * b
              let absProd = prod < 0n ? -prod : prod
              Math.BigInt.gcd(a, b) * Math.BigInt.lcm(a, b) == absProd
            },
          ),
        )->toEqual(Pass)
      },
    )
  })
})

describe("Serializable and JSONSerializable round-trip laws", () => {
  describe("Serializable", () => {
    test(
      "Int round-trip",
      () => {
        let samples = Rng.sample(Rng.int, ~seed=701, ~count=80, ~corpus=fullIntCorpus)
        expect(
          checkAll(
            samples,
            x => Serializable.Int.fromString(Serializable.Int.toString(x)) == Some(x),
          ),
        )->toEqual(Pass)
      },
    )

    test(
      "String round-trip",
      () => {
        let samples = Rng.sample(Rng.string, ~seed=702, ~count=80, ~corpus=stringCorpus)
        expect(
          checkAll(
            samples,
            x => Serializable.String.fromString(Serializable.String.toString(x)) == Some(x),
          ),
        )->toEqual(Pass)
      },
    )

    test(
      "Float round-trip",
      () => {
        let samples = Rng.sample(Rng.finiteFloat, ~seed=703, ~count=80, ~corpus=allFloatCorpus)
        expect(
          checkAll(
            samples,
            x =>
              switch Serializable.Float.fromString(Serializable.Float.toString(x)) {
              | Some(y) => floatEq(x, y)
              | None => false
              },
          ),
        )->toEqual(Pass)
      },
    )

    test(
      "BigInt round-trip",
      () => {
        let samples = Rng.sample(Rng.bigInt, ~seed=704, ~count=80, ~corpus=bigIntCorpus)
        expect(
          checkAll(
            samples,
            x => Serializable.BigInt.fromString(Serializable.BigInt.toString(x)) == Some(x),
          ),
        )->toEqual(Pass)
      },
    )

    test(
      "Tuple2IntString round-trip",
      () => {
        let samples = Rng.sample(
          Rng.tuple2(Rng.int, Rng.string),
          ~seed=705,
          ~count=80,
          ~corpus=[
            (0, ""),
            (-1, ":"),
            (42, "a:b:c"),
            (Int.Constants.minValue, "🚀:λ"),
            (Int.Constants.maxValue, "  \t\n "),
          ],
        )
        expect(
          checkAll(
            samples,
            x =>
              Serializable.Tuple2IntString.fromString(Serializable.Tuple2IntString.toString(x)) ==
                Some(x),
          ),
        )->toEqual(Pass)
      },
    )

    test(
      "Tuple2StringInt round-trip",
      () => {
        let samples = Rng.sample(
          Rng.tuple2(Rng.string, Rng.int),
          ~seed=706,
          ~count=80,
          ~corpus=[
            ("", 0),
            (":", -1),
            ("a:b:c", 42),
            ("🚀:λ", Int.Constants.minValue),
            ("  \t\n ", Int.Constants.maxValue),
          ],
        )
        expect(
          checkAll(
            samples,
            x =>
              Serializable.Tuple2StringInt.fromString(Serializable.Tuple2StringInt.toString(x)) ==
                Some(x),
          ),
        )->toEqual(Pass)
      },
    )

    test(
      "Tuple3IntIntInt round-trip",
      () => {
        let samples = Rng.sample(
          Rng.tuple3(Rng.int, Rng.int, Rng.int),
          ~seed=707,
          ~count=80,
          ~corpus=[(0, 0, 0), (-1, 0, 1), (Int.Constants.minValue, 0, Int.Constants.maxValue)],
        )
        expect(
          checkAll(
            samples,
            x =>
              Serializable.Tuple3IntIntInt.fromString(Serializable.Tuple3IntIntInt.toString(x)) ==
                Some(x),
          ),
        )->toEqual(Pass)
      },
    )

    test(
      "MakeArray(JSONSerializable.Int) round-trip",
      () => {
        module ArrInt = Serializable.MakeArray(JSONSerializable.Int)
        let samples = Rng.sample(
          Rng.array(Rng.int, ~maxLen=8),
          ~seed=708,
          ~count=80,
          ~corpus=[[], [0], fullIntCorpus],
        )
        expect(checkAll(samples, x => ArrInt.fromString(ArrInt.toString(x)) == Some(x)))->toEqual(
          Pass,
        )
      },
    )

    test(
      "MakeTuple2(JSONSerializable.Int, JSONSerializable.String) round-trip",
      () => {
        module Tup2 = Serializable.MakeTuple2(JSONSerializable.Int, JSONSerializable.String)
        let samples = Rng.sample(
          Rng.tuple2(Rng.int, Rng.string),
          ~seed=709,
          ~count=80,
          ~corpus=[
            (0, ""),
            (-1, "a:b"),
            (Int.Constants.minValue, "\"quoted\"\\🚀"),
            (Int.Constants.maxValue, "日本語"),
          ],
        )
        expect(checkAll(samples, x => Tup2.fromString(Tup2.toString(x)) == Some(x)))->toEqual(Pass)
      },
    )

    test(
      "MakeTuple3(JSONSerializable.Int, JSONSerializable.Float, JSONSerializable.Bool) round-trip",
      () => {
        module Tup3 = Serializable.MakeTuple3(
          JSONSerializable.Int,
          JSONSerializable.Float,
          JSONSerializable.Bool,
        )
        let samples = Rng.sample(
          Rng.tuple3(Rng.int, Rng.finiteFloat, Rng.bool),
          ~seed=710,
          ~count=80,
          ~corpus=[
            (0, 0.0, false),
            (-1, Float.Constants.nan, true),
            (Int.Constants.minValue, Float.Constants.negativeInfinity, false),
            (Int.Constants.maxValue, Float.Constants.positiveInfinity, true),
          ],
        )
        expect(
          checkAll(
            samples,
            ((a, b, c) as x) =>
              switch Tup3.fromString(Tup3.toString(x)) {
              | Some((a2, b2, c2)) => a == a2 && floatEq(b, b2) && c == c2
              | None => false
              },
          ),
        )->toEqual(Pass)
      },
    )

    test(
      "CodecIntInt round-trip",
      () => {
        let samples = Rng.sample(
          Rng.tuple2(Rng.int, Rng.int),
          ~seed=711,
          ~count=100,
          ~corpus=[
            (0, 0),
            (-1, -1),
            (1, -1),
            (-1, 1),
            (Int.Constants.minValue, Int.Constants.minValue),
            (Int.Constants.maxValue, Int.Constants.maxValue),
            (Int.Constants.minValue, Int.Constants.maxValue),
            (Int.Constants.maxValue, Int.Constants.minValue),
            (Int.Constants.minValue, 0),
            (0, Int.Constants.minValue),
            (Int.Constants.maxValue, 0),
            (0, Int.Constants.maxValue),
          ],
        )
        expect(
          checkAll(
            samples,
            x => Serializable.CodecIntInt.decodeUnsafe(Serializable.CodecIntInt.encode(x)) == x,
          ),
        )->toEqual(Pass)
      },
    )
  })

  describe("JSONSerializable", () => {
    test(
      "Int round-trip",
      () => {
        let samples = Rng.sample(Rng.int, ~seed=801, ~count=80, ~corpus=fullIntCorpus)
        expect(
          checkAll(
            samples,
            x => JSONSerializable.Int.jsonDecode(JSONSerializable.Int.jsonEncode(x)) == Some(x),
          ),
        )->toEqual(Pass)
      },
    )

    test(
      "String round-trip",
      () => {
        let samples = Rng.sample(Rng.string, ~seed=802, ~count=80, ~corpus=stringCorpus)
        expect(
          checkAll(
            samples,
            x =>
              JSONSerializable.String.jsonDecode(JSONSerializable.String.jsonEncode(x)) == Some(x),
          ),
        )->toEqual(Pass)
      },
    )

    test(
      "Bool round-trip",
      () => {
        expect(
          checkAll(
            [true, false],
            x => JSONSerializable.Bool.jsonDecode(JSONSerializable.Bool.jsonEncode(x)) == Some(x),
          ),
        )->toEqual(Pass)
      },
    )

    test(
      "Float round-trip",
      () => {
        let samples = Rng.sample(Rng.finiteFloat, ~seed=803, ~count=80, ~corpus=allFloatCorpus)
        expect(
          checkAll(
            samples,
            x =>
              switch JSONSerializable.Float.jsonDecode(JSONSerializable.Float.jsonEncode(x)) {
              | Some(y) => floatEq(x, y)
              | None => false
              },
          ),
        )->toEqual(Pass)
      },
    )
  })
})

module MakeImmutableSetLaws = (S: Immutable.Set.S) => {
  let run = (
    name: string,
    compareElem: (S.a, S.a) => Ordering.t,
    genElem: Rng.gen<S.a>,
    seed: int,
  ) => {
    let genSet = state => {
      let (arr, s1) = Rng.array(genElem, ~maxLen=10)(state)
      (S.fromArray(arr), s1)
    }

    let singles = Rng.sample(genSet, ~seed, ~count=60, ~corpus=[S.empty])
    let pairs = Rng.sample(
      Rng.tuple2(genSet, genSet),
      ~seed=seed + 1,
      ~count=60,
      ~corpus=[(S.empty, S.empty)],
    )
    let triples = Rng.sample(
      Rng.tuple3(genSet, genSet, genSet),
      ~seed=seed + 2,
      ~count=60,
      ~corpus=[(S.empty, S.empty, S.empty)],
    )
    let setAndElem = Rng.sample(Rng.tuple2(genSet, genElem), ~seed=seed + 3, ~count=60)

    describe(name, () => {
      test(
        "union commutativity",
        () => {
          expect(checkAll(pairs, ((a, b)) => S.equal(S.union(a, b), S.union(b, a))))->toEqual(Pass)
        },
      )

      test(
        "union associativity",
        () => {
          expect(
            checkAll(
              triples,
              ((a, b, c)) => S.equal(S.union(S.union(a, b), c), S.union(a, S.union(b, c))),
            ),
          )->toEqual(Pass)
        },
      )

      test(
        "union idempotence",
        () => {
          expect(checkAll(singles, a => S.equal(S.union(a, a), a)))->toEqual(Pass)
        },
      )

      test(
        "union identity",
        () => {
          expect(
            checkAll(
              singles,
              a => S.equal(S.union(a, S.empty), a) && S.equal(S.union(S.empty, a), a),
            ),
          )->toEqual(Pass)
        },
      )

      test(
        "intersection commutativity",
        () => {
          expect(
            checkAll(pairs, ((a, b)) => S.equal(S.intersection(a, b), S.intersection(b, a))),
          )->toEqual(Pass)
        },
      )

      test(
        "intersection associativity",
        () => {
          expect(
            checkAll(
              triples,
              ((a, b, c)) =>
                S.equal(
                  S.intersection(S.intersection(a, b), c),
                  S.intersection(a, S.intersection(b, c)),
                ),
            ),
          )->toEqual(Pass)
        },
      )

      test(
        "intersection idempotence",
        () => {
          expect(checkAll(singles, a => S.equal(S.intersection(a, a), a)))->toEqual(Pass)
        },
      )

      test(
        "intersection with empty is empty",
        () => {
          expect(
            checkAll(
              singles,
              a => S.isEmpty(S.intersection(a, S.empty)) && S.isEmpty(S.intersection(S.empty, a)),
            ),
          )->toEqual(Pass)
        },
      )

      test(
        "absorption laws",
        () => {
          expect(
            checkAll(
              pairs,
              ((a, b)) =>
                S.equal(S.union(a, S.intersection(a, b)), a) &&
                S.equal(S.intersection(a, S.union(a, b)), a),
            ),
          )->toEqual(Pass)
        },
      )

      test(
        "distributivity of intersection over union",
        () => {
          expect(
            checkAll(
              triples,
              ((a, b, c)) =>
                S.equal(
                  S.intersection(a, S.union(b, c)),
                  S.union(S.intersection(a, b), S.intersection(a, c)),
                ),
            ),
          )->toEqual(Pass)
        },
      )

      test(
        "distributivity of union over intersection",
        () => {
          expect(
            checkAll(
              triples,
              ((a, b, c)) =>
                S.equal(
                  S.union(a, S.intersection(b, c)),
                  S.intersection(S.union(a, b), S.union(a, c)),
                ),
            ),
          )->toEqual(Pass)
        },
      )

      test(
        "De Morgan's laws",
        () => {
          expect(
            checkAll(
              triples,
              ((a, b, c)) => {
                let u = S.union(S.union(a, b), c)
                let law1 = S.equal(
                  S.difference(u, S.union(a, b)),
                  S.intersection(S.difference(u, a), S.difference(u, b)),
                )
                let law2 = S.equal(
                  S.difference(u, S.intersection(a, b)),
                  S.union(S.difference(u, a), S.difference(u, b)),
                )
                law1 && law2
              },
            ),
          )->toEqual(Pass)
        },
      )

      test(
        "symmetricDifference commutativity",
        () => {
          expect(
            checkAll(
              pairs,
              ((a, b)) => S.equal(S.symmetricDifference(a, b), S.symmetricDifference(b, a)),
            ),
          )->toEqual(Pass)
        },
      )

      test(
        "symmetricDifference associativity",
        () => {
          expect(
            checkAll(
              triples,
              ((a, b, c)) =>
                S.equal(
                  S.symmetricDifference(S.symmetricDifference(a, b), c),
                  S.symmetricDifference(a, S.symmetricDifference(b, c)),
                ),
            ),
          )->toEqual(Pass)
        },
      )

      test(
        "symmetricDifference identity",
        () => {
          expect(
            checkAll(
              singles,
              a =>
                S.equal(S.symmetricDifference(a, S.empty), a) &&
                S.equal(S.symmetricDifference(S.empty, a), a),
            ),
          )->toEqual(Pass)
        },
      )

      test(
        "symmetricDifference self-inverse",
        () => {
          expect(checkAll(singles, a => S.isEmpty(S.symmetricDifference(a, a))))->toEqual(Pass)
        },
      )

      test(
        "split partition invariant",
        () => {
          expect(
            checkAll(
              setAndElem,
              ((s, x)) => {
                let (less, present, greater) = S.split(s, x)
                let combined = S.union(less, greater)
                let reconstructed = present ? S.add(combined, x) : combined
                present == S.has(s, x) &&
                S.every(less, e => Ordering.isLess(compareElem(e, x))) &&
                S.every(greater, e => Ordering.isGreater(compareElem(e, x))) &&
                S.equal(reconstructed, s)
              },
            ),
          )->toEqual(Pass)
        },
      )

      test(
        "min and max invariants",
        () => {
          expect(
            checkAll(
              singles,
              s => {
                let minOk = switch S.min(s) {
                | None => S.isEmpty(s)
                | Some(m) =>
                  S.has(s, m) && S.every(s, e => !Ordering.isLess(compareElem(e, m)))
                }
                let maxOk = switch S.max(s) {
                | None => S.isEmpty(s)
                | Some(m) =>
                  S.has(s, m) && S.every(s, e => !Ordering.isGreater(compareElem(e, m)))
                }
                minOk && maxOk
              },
            ),
          )->toEqual(Pass)
        },
      )

      test(
        "popMin and popMax invariants",
        () => {
          expect(
            checkAll(
              singles,
              s => {
                let popMinOk = switch S.popMin(s) {
                | None => S.isEmpty(s)
                | Some((m, rest)) =>
                  S.min(s) == Some(m) &&
                  !S.has(rest, m) &&
                  S.size(rest) == S.size(s) - 1 &&
                  S.equal(S.add(rest, m), s)
                }
                let popMaxOk = switch S.popMax(s) {
                | None => S.isEmpty(s)
                | Some((m, rest)) =>
                  S.max(s) == Some(m) &&
                  !S.has(rest, m) &&
                  S.size(rest) == S.size(s) - 1 &&
                  S.equal(S.add(rest, m), s)
                }
                popMinOk && popMaxOk
              },
            ),
          )->toEqual(Pass)
        },
      )

      test(
        "equal agrees with compare",
        () => {
          expect(
            checkAll(pairs, ((a, b)) => S.equal(a, b) == Ordering.isEqual(S.compare(a, b))),
          )->toEqual(Pass)
        },
      )

      test(
        "compare reflexivity",
        () => {
          expect(checkAll(singles, a => S.compare(a, a) == Ordering.equal))->toEqual(Pass)
        },
      )

      test(
        "compare antisymmetry",
        () => {
          expect(
            checkAll(pairs, ((a, b)) => S.compare(a, b) == Ordering.invert(S.compare(b, a))),
          )->toEqual(Pass)
        },
      )

      test(
        "compare transitivity",
        () => {
          expect(
            checkAll(
              triples,
              ((a, b, c)) => {
                let ab = S.compare(a, b)
                let bc = S.compare(b, c)
                let ac = S.compare(a, c)
                let weakOk =
                  !Ordering.isGreater(ab) && !Ordering.isGreater(bc)
                    ? !Ordering.isGreater(ac)
                    : true
                let strictOk =
                  Ordering.isLess(ab) && Ordering.isLess(bc) ? Ordering.isLess(ac) : true
                weakOk && strictOk
              },
            ),
          )->toEqual(Pass)
        },
      )

      test(
        "persistence across add and delete",
        () => {
          expect(
            checkAll(
              setAndElem,
              ((s, x)) => {
                let before = S.toArray(s)
                let _ = S.add(s, x)
                let _ = S.delete(s, x)
                S.toArray(s) == before && S.equal(s, S.fromArray(before))
              },
            ),
          )->toEqual(Pass)
        },
      )
    })
  }
}

describe("Immutable.Set algebraic laws", () => {
  module IntSetLaws = MakeImmutableSetLaws(Immutable.Set.Value.Int)
  module Tuple2IntIntSetLaws = MakeImmutableSetLaws(Immutable.Set.Value.Tuple2.IntInt)

  let compareIntInt = ((a1, b1), (a2, b2)) => {
    let c = Int.compare(a1, a2)
    Ordering.isEqual(c) ? Int.compare(b1, b2) : c
  }

  IntSetLaws.run("Immutable.Set.Value.Int", Int.compare, Rng.intRange(-8, 8), 900)
  Tuple2IntIntSetLaws.run(
    "Immutable.Set.Value.Tuple2.IntInt",
    compareIntInt,
    Rng.tuple2(Rng.intRange(-3, 3), Rng.intRange(-3, 3)),
    910,
  )
})

module MakeImmutableMapLaws = (M: Immutable.Map.S) => {
  let intEq = (a: int, b: int): bool => a == b

  let run = (
    name: string,
    compareKey: (M.key, M.key) => Ordering.t,
    genKey: Rng.gen<M.key>,
    seed: int,
  ) => {
    let genMap = state => {
      let (entries, s1) = Rng.array(Rng.tuple2(genKey, smallInt), ~maxLen=10)(state)
      (M.fromArray(entries), s1)
    }

    let singles = Rng.sample(genMap, ~seed, ~count=60, ~corpus=[M.empty])
    let triples = Rng.sample(
      Rng.tuple3(genMap, genMap, genMap),
      ~seed=seed + 1,
      ~count=60,
      ~corpus=[(M.empty, M.empty, M.empty)],
    )
    let mapKeyVal = Rng.sample(Rng.tuple3(genMap, genKey, smallInt), ~seed=seed + 2, ~count=60)
    let mapKeyKeyVal = Rng.sample(
      Rng.tuple4(genMap, genKey, genKey, smallInt),
      ~seed=seed + 3,
      ~count=60,
    )
    let mapAndKey = Rng.sample(Rng.tuple2(genMap, genKey), ~seed=seed + 4, ~count=60)

    let g = (x: int): string => Int.toString(x * 3 + 1)
    let f = (s: string): int => String.length(s) * 2 - 5

    describe(name, () => {
      test(
        "functor identity: map(id) == id",
        () => {
          expect(checkAll(singles, m => M.equal(M.map(m, Function.id), m, intEq)))->toEqual(Pass)
        },
      )

      test(
        "functor composition: map(compose(f, g)) == map(g)->map(f)",
        () => {
          expect(
            checkAll(
              singles,
              m => M.equal(M.map(m, Function.compose(f, g)), m->M.map(g)->M.map(f), intEq),
            ),
          )->toEqual(Pass)
        },
      )

      test(
        "lookup after insert returns inserted value and leaves other keys unchanged",
        () => {
          expect(
            checkAll(
              mapKeyKeyVal,
              ((m, k, k2, v)) => {
                let m2 = M.set(m, k, v)
                let insertedOk = M.get(m2, k) == Some(v)
                let otherOk = Ordering.isEqual(compareKey(k2, k))
                  ? true
                  : M.get(m2, k2) == M.get(m, k2)
                insertedOk && otherOk
              },
            ),
          )->toEqual(Pass)
        },
      )

      test(
        "lookup after delete returns None and leaves other keys unchanged",
        () => {
          expect(
            checkAll(
              mapKeyKeyVal,
              ((m, k, k2, _v)) => {
                let m2 = M.delete(m, k)
                let deletedOk = M.get(m2, k) == None
                let otherOk = Ordering.isEqual(compareKey(k2, k))
                  ? true
                  : M.get(m2, k2) == M.get(m, k2)
                deletedOk && otherOk
              },
            ),
          )->toEqual(Pass)
        },
      )

      test(
        "split partition invariant",
        () => {
          expect(
            checkAll(
              mapAndKey,
              ((m, k)) => {
                let (less, valOpt, greater) = M.split(m, k)
                let combined = M.unionWith(less, greater, (a, _) => a)
                let reconstructed = switch valOpt {
                | Some(v) => M.set(combined, k, v)
                | None => combined
                }
                valOpt == M.get(m, k) &&
                M.every(less, (k2, _) => Ordering.isLess(compareKey(k2, k))) &&
                M.every(greater, (k2, _) => Ordering.isGreater(compareKey(k2, k))) &&
                M.equal(reconstructed, m, intEq)
              },
            ),
          )->toEqual(Pass)
        },
      )

      test(
        "minEntry and maxEntry invariants",
        () => {
          expect(
            checkAll(
              singles,
              m => {
                let minOk = switch M.minEntry(m) {
                | None => M.isEmpty(m)
                | Some((k, v)) =>
                  M.get(m, k) == Some(v) &&
                  M.every(m, (k2, _) => !Ordering.isLess(compareKey(k2, k)))
                }
                let maxOk = switch M.maxEntry(m) {
                | None => M.isEmpty(m)
                | Some((k, v)) =>
                  M.get(m, k) == Some(v) &&
                  M.every(m, (k2, _) => !Ordering.isGreater(compareKey(k2, k)))
                }
                minOk && maxOk
              },
            ),
          )->toEqual(Pass)
        },
      )

      test(
        "popMin and popMax invariants",
        () => {
          expect(
            checkAll(
              singles,
              m => {
                let popMinOk = switch M.popMin(m) {
                | None => M.isEmpty(m)
                | Some(((k, v), rest)) =>
                  M.minEntry(m) == Some((k, v)) &&
                  !M.has(rest, k) &&
                  M.size(rest) == M.size(m) - 1 &&
                  M.equal(M.set(rest, k, v), m, intEq)
                }
                let popMaxOk = switch M.popMax(m) {
                | None => M.isEmpty(m)
                | Some(((k, v), rest)) =>
                  M.maxEntry(m) == Some((k, v)) &&
                  !M.has(rest, k) &&
                  M.size(rest) == M.size(m) - 1 &&
                  M.equal(M.set(rest, k, v), m, intEq)
                }
                popMinOk && popMaxOk
              },
            ),
          )->toEqual(Pass)
        },
      )

      test(
        "unionWith associativity for associative combiner",
        () => {
          let combine = (a, b) => a + b
          expect(
            checkAll(
              triples,
              ((a, b, c)) =>
                M.equal(
                  M.unionWith(M.unionWith(a, b, combine), c, combine),
                  M.unionWith(a, M.unionWith(b, c, combine), combine),
                  intEq,
                ),
            ),
          )->toEqual(Pass)
        },
      )

      test(
        "persistence across set, delete, and update",
        () => {
          expect(
            checkAll(
              mapKeyVal,
              ((m, k, v)) => {
                let before = M.toArray(m)
                let _ = M.set(m, k, v)
                let _ = M.delete(m, k)
                let _ = M.update(
                  m,
                  k,
                  opt =>
                    switch opt {
                    | Some(x) => Some(x + 1)
                    | None => Some(v)
                    },
                )
                M.toArray(m) == before && M.equal(m, M.fromArray(before), intEq)
              },
            ),
          )->toEqual(Pass)
        },
      )
    })
  }
}

describe("Immutable.Map algebraic laws", () => {
  module IntMapLaws = MakeImmutableMapLaws(Immutable.Map.Key.Int)
  module Tuple2IntIntMapLaws = MakeImmutableMapLaws(Immutable.Map.Key.Tuple2.IntInt)

  let compareIntInt = ((a1, b1), (a2, b2)) => {
    let c = Int.compare(a1, a2)
    Ordering.isEqual(c) ? Int.compare(b1, b2) : c
  }

  IntMapLaws.run("Immutable.Map.Key.Int", Int.compare, Rng.intRange(-8, 8), 950)
  Tuple2IntIntMapLaws.run(
    "Immutable.Map.Key.Tuple2.IntInt",
    compareIntInt,
    Rng.tuple2(Rng.intRange(-3, 3), Rng.intRange(-3, 3)),
    960,
  )
})
