open Jest
open Expect

module JSONSerializable = StdlibFp.JSONSerializable
module Serializable = StdlibFp.Serializable

// Compile-time verification that primitive Serializable modules conform to Serializable.S
module StringMap = StdlibFp.Map.Make(Serializable.String)
module IntMap = StdlibFp.Map.Make(Serializable.Int)
module FloatMap = StdlibFp.Map.Make(Serializable.Float)
module BigIntMap = StdlibFp.Map.Make(Serializable.BigInt)
module BigIntSet = StdlibFp.Set.Make(Serializable.BigInt)

describe("JSONSerializable", () => {
  describe("Int", () => {
    test("round-trips through JSON.t", () => {
      let encoded: JSON.t = JSONSerializable.Int.jsonEncode(42)
      expect(JSONSerializable.Int.jsonDecode(encoded))->toEqual(Some(42))
    })

    test("returns None for non-number JSON", () => {
      let encoded: JSON.t = JSON.Encode.string("42")
      expect(JSONSerializable.Int.jsonDecode(encoded))->toEqual(None)
    })

    test("decodes valid boundary ints and zero", () => {
      expect((
        JSONSerializable.Int.jsonDecode(JSON.Encode.float(-2147483648.0)),
        JSONSerializable.Int.jsonDecode(JSON.Encode.float(2147483647.0)),
        JSONSerializable.Int.jsonDecode(JSON.Encode.float(0.0)),
      ))->toEqual((Some(Int.Constants.minValue), Some(Int.Constants.maxValue), Some(0)))
    })

    test("returns None for non-integer floats", () => {
      expect((
        JSONSerializable.Int.jsonDecode(JSON.Encode.float(1.9)),
        JSONSerializable.Int.jsonDecode(JSON.Encode.float(-3.7)),
      ))->toEqual((None, None))
    })

    test("returns None for out-of-32-bit-range and non-finite floats", () => {
      expect((
        JSONSerializable.Int.jsonDecode(JSON.Encode.float(2147483648.0)),
        JSONSerializable.Int.jsonDecode(JSON.Encode.float(-2147483649.0)),
        JSONSerializable.Int.jsonDecode(JSON.Encode.float(1e20)),
        JSONSerializable.Int.jsonDecode(JSON.Encode.float(Float.Constants.nan)),
        JSONSerializable.Int.jsonDecode(JSON.Encode.float(Float.Constants.positiveInfinity)),
      ))->toEqual((None, None, None, None, None))
    })
  })

  describe("String", () => {
    test("round-trips through JSON.t", () => {
      let encoded: JSON.t = JSONSerializable.String.jsonEncode("hello")
      expect(JSONSerializable.String.jsonDecode(encoded))->toEqual(Some("hello"))
    })

    test("returns None for non-string JSON", () => {
      let encoded: JSON.t = JSON.Encode.int(123)
      expect(JSONSerializable.String.jsonDecode(encoded))->toEqual(None)
    })
  })

  describe("Bool", () => {
    test("round-trips through JSON.t", () => {
      let encoded: JSON.t = JSONSerializable.Bool.jsonEncode(true)
      expect(JSONSerializable.Bool.jsonDecode(encoded))->toEqual(Some(true))
    })

    test("returns None for non-bool JSON", () => {
      let encoded: JSON.t = JSON.Encode.string("true")
      expect(JSONSerializable.Bool.jsonDecode(encoded))->toEqual(None)
    })
  })

  describe("Float", () => {
    test("round-trips through JSON.t", () => {
      let encoded: JSON.t = JSONSerializable.Float.jsonEncode(3.14)
      expect((JSON.stringify(encoded), JSONSerializable.Float.jsonDecode(encoded)))->toEqual((
        "3.14",
        Some(3.14),
      ))
    })

    test("encodes and decodes NaN, Infinity, and -Infinity distinctly through JSON.stringify", () => {
      let nan = Float.Constants.nan
      let posInf = Float.Constants.positiveInfinity
      let negInf = Float.Constants.negativeInfinity

      let nanJson = JSONSerializable.Float.jsonEncode(nan)->JSON.stringify
      let posInfJson = JSONSerializable.Float.jsonEncode(posInf)->JSON.stringify
      let negInfJson = JSONSerializable.Float.jsonEncode(negInf)->JSON.stringify

      let decodedNan = nanJson->JSON.parseExn->JSONSerializable.Float.jsonDecode
      let decodedPosInf = posInfJson->JSON.parseExn->JSONSerializable.Float.jsonDecode
      let decodedNegInf = negInfJson->JSON.parseExn->JSONSerializable.Float.jsonDecode

      expect((
        nanJson,
        posInfJson,
        negInfJson,
        decodedNan->Option.mapOr(false, Float.isNaN),
        decodedPosInf,
        decodedNegInf,
      ))->toEqual((
        "\"NaN\"",
        "\"Infinity\"",
        "\"-Infinity\"",
        true,
        Some(posInf),
        Some(negInf),
      ))
    })

    test("returns None for non-float JSON", () => {
      expect((
        JSONSerializable.Float.jsonDecode(JSON.Encode.bool(false)),
        JSONSerializable.Float.jsonDecode(JSON.Encode.null),
        JSONSerializable.Float.jsonDecode(JSON.Encode.string("3.14")),
      ))->toEqual((None, None, None))
    })
  })
})

describe("Serializable primitives", () => {
  describe("String", () => {
    test("toString and fromString", () => {
      let s = Serializable.String.toString("abc")
      expect((s, Serializable.String.fromString(s)))->toEqual(("abc", Some("abc")))
    })
  })

  describe("Int", () => {
    test("toString and fromString on valid input", () => {
      let s = Serializable.Int.toString(42)
      expect((s, Serializable.Int.fromString(s)))->toEqual(("42", Some(42)))
    })

    test("fromString returns None on invalid input", () => {
      expect((
        Serializable.Int.fromString("not-an-int"),
        Serializable.Int.fromString("123abc"),
        Serializable.Int.fromString(" 42 "),
        Serializable.Int.fromString(""),
        Serializable.Int.fromString("2147483648"),
        Serializable.Int.fromString("-2147483649"),
      ))->toEqual((None, None, None, None, None, None))
    })

    test("fromString handles 32-bit boundary ints", () => {
      expect((
        Serializable.Int.fromString("-2147483648"),
        Serializable.Int.fromString("2147483647"),
      ))->toEqual((Some(Int.Constants.minValue), Some(Int.Constants.maxValue)))
    })
  })

  describe("Float", () => {
    test("toString and fromString on valid input", () => {
      let s = Serializable.Float.toString(3.5)
      expect((s, Serializable.Float.fromString(s)))->toEqual(("3.5", Some(3.5)))
    })

    test("round-trips NaN, Infinity, and -Infinity", () => {
      let nan = Float.Constants.nan
      let posInf = Float.Constants.positiveInfinity
      let negInf = Float.Constants.negativeInfinity

      let sNan = Serializable.Float.toString(nan)
      let sPosInf = Serializable.Float.toString(posInf)
      let sNegInf = Serializable.Float.toString(negInf)

      expect((
        sNan,
        Serializable.Float.fromString(sNan)->Option.mapOr(false, Float.isNaN),
        Serializable.Float.fromString(sPosInf),
        Serializable.Float.fromString(sNegInf),
      ))->toEqual(("NaN", true, Some(posInf), Some(negInf)))
    })

    test("works with Map.Make on NaN, Infinity, and -Infinity", () => {
      let nan = Float.Constants.nan
      let posInf = Float.Constants.positiveInfinity
      let negInf = Float.Constants.negativeInfinity

      let m = FloatMap.fromArray([(nan, "nan"), (posInf, "posInf"), (negInf, "negInf")])
      let keys = m->FloatMap.keys->Iterator.toArray
      let values = m->FloatMap.values->Iterator.toArray
      let entries = m->FloatMap.entries->Iterator.toArray
      let forEachEntries = []
      m->FloatMap.forEachWithKey((v, k) => forEachEntries->Array.push((k, v)))

      expect((
        m->FloatMap.size,
        m->FloatMap.get(nan),
        m->FloatMap.get(posInf),
        m->FloatMap.get(negInf),
        keys,
        values,
        entries,
        forEachEntries,
      ))->toEqual((
        3,
        Some("nan"),
        Some("posInf"),
        Some("negInf"),
        [nan, posInf, negInf],
        ["nan", "posInf", "negInf"],
        [(nan, "nan"), (posInf, "posInf"), (negInf, "negInf")],
        [(nan, "nan"), (posInf, "posInf"), (negInf, "negInf")],
      ))
    })

    test("fromString returns None on invalid input", () => {
      expect(Serializable.Float.fromString("not-a-float"))->toEqual(None)
    })
  })

  describe("BigInt", () => {
    test("toString and fromString on valid input", () => {
      let n = 12345678901234567890n
      let s = Serializable.BigInt.toString(n)
      expect((s, Serializable.BigInt.fromString(s)))->toEqual(("12345678901234567890", Some(n)))
    })

    test("fromString returns None on invalid input", () => {
      expect(Serializable.BigInt.fromString("not-a-bigint"))->toEqual(None)
    })

    test("works with Map.Make and Set.Make functors", () => {
      let m = BigIntMap.make()
      m->BigIntMap.set(10n, "ten")
      let s = BigIntSet.fromArray([10n, 20n])
      expect((m->BigIntMap.get(10n), s->BigIntSet.has(20n)))->toEqual((Some("ten"), true))
    })
  })
})

describe("Serializable.MakeArray", () => {
  module IntArray = Serializable.MakeArray(JSONSerializable.Int)

  test("round-trips valid array", () => {
    let s = IntArray.toString([1, 2, 3])
    expect(IntArray.fromString(s))->toEqual(Some([1, 2, 3]))
  })

  test("fromString returns None on invalid JSON", () => {
    expect(IntArray.fromString("{bad json"))->toEqual(None)
  })

  test("fromString returns None on non-array JSON", () => {
    expect(IntArray.fromString("{\"a\":1}"))->toEqual(None)
  })

  test("fromString returns None when any element fails to decode", () => {
    expect(IntArray.fromString("[1, \"two\", 3]"))->toEqual(None)
  })
})

describe("Serializable.MakeTuple2", () => {
  module IntStringTuple = Serializable.MakeTuple2(JSONSerializable.Int, JSONSerializable.String)

  test("round-trips valid tuple2", () => {
    let s = IntStringTuple.toString((7, "seven"))
    expect(IntStringTuple.fromString(s))->toEqual(Some((7, "seven")))
  })

  test("fromString returns None on invalid JSON", () => {
    expect(IntStringTuple.fromString("not json"))->toEqual(None)
  })

  test("fromString returns None on wrong element types", () => {
    expect(IntStringTuple.fromString("[\"wrong\", 7]"))->toEqual(None)
  })

  test("fromString returns None on wrong tuple arity", () => {
    expect((
      IntStringTuple.fromString("[7]"),
      IntStringTuple.fromString("[7, \"seven\", true]"),
    ))->toEqual((None, None))
  })
})

describe("Serializable.MakeTuple3", () => {
  module IntStringBoolTuple = Serializable.MakeTuple3(
    JSONSerializable.Int,
    JSONSerializable.String,
    JSONSerializable.Bool,
  )

  test("round-trips valid tuple3", () => {
    let s = IntStringBoolTuple.toString((1, "a", true))
    expect(IntStringBoolTuple.fromString(s))->toEqual(Some((1, "a", true)))
  })

  test("fromString returns None on invalid JSON", () => {
    expect(IntStringBoolTuple.fromString("not json"))->toEqual(None)
  })

  test("fromString returns None on wrong element types", () => {
    expect(IntStringBoolTuple.fromString("[1, \"a\", 123]"))->toEqual(None)
  })

  test("fromString returns None on wrong tuple arity", () => {
    expect((
      IntStringBoolTuple.fromString("[1, \"a\"]"),
      IntStringBoolTuple.fromString("[1, \"a\", true, 99]"),
    ))->toEqual((None, None))
  })
})

describe("Serializable.CodecIntInt", () => {
  test("round-trips 32-bit boundary and signed int pairs", () => {
    let min = Int.Constants.minValue
    let max = Int.Constants.maxValue
    let samples = [
      (0, 0),
      (1, -1),
      (-1, 1),
      (-1, -1),
      (min, min),
      (min, max),
      (max, min),
      (max, max),
      (0, min),
      (min, 0),
      (123456789, -987654321),
    ]
    let decoded = samples->Array.map(p => p->Serializable.CodecIntInt.encode->Serializable.CodecIntInt.decodeUnsafe)
    expect(decoded)->toEqual(samples)
  })

  test("distinct pairs produce distinct Map.Key.Tuple2.IntInt and Set.Value.Tuple2.IntInt entries", () => {
    let min = Int.Constants.minValue
    let max = Int.Constants.maxValue
    let samples = [(0, 0), (0, -1), (-1, 0), (-1, -1), (min, max), (max, min), (min, min), (max, max)]
    let m = StdlibFp.Map.Key.Tuple2.IntInt.fromArray(samples->Array.mapWithIndex((p, i) => (p, i)))
    let s = StdlibFp.Set.Value.Tuple2.IntInt.fromArray(samples)
    expect((
      m->StdlibFp.Map.Key.Tuple2.IntInt.size,
      m->StdlibFp.Map.Key.Tuple2.IntInt.get((min, max)),
      s->StdlibFp.Set.Value.Tuple2.IntInt.size,
      s->StdlibFp.Set.Value.Tuple2.IntInt.has((max, min)),
    ))->toEqual((8, Some(4), 8, true))
  })
})

describe("Serializable.Tuple2IntString", () => {
  test("round-trips strings containing colons, quotes, and empty string", () => {
    let samples = [(0, ""), (-42, "a:b:c"), (99, "\"quoted\",\\slash")]
    let decoded = samples->Array.map(p => p->Serializable.Tuple2IntString.toString->Serializable.Tuple2IntString.fromString)
    expect(decoded)->toEqual(samples->Array.map(p => Some(p)))
  })

  test("fromString returns None on invalid input", () => {
    expect((
      Serializable.Tuple2IntString.fromString("no-delimiter"),
      Serializable.Tuple2IntString.fromString("123x"),
      Serializable.Tuple2IntString.fromString("abc:hello"),
      Serializable.Tuple2IntString.fromString("12abc:hello"),
      Serializable.Tuple2IntString.fromString(" 12:hello"),
    ))->toEqual((None, None, None, None, None))
  })
})

describe("Serializable.Tuple2StringInt", () => {
  test("round-trips strings containing colons, quotes, and empty string", () => {
    let samples = [("", 0), ("a:b:c", -42), ("\"quoted\",\\slash", 99)]
    let decoded = samples->Array.map(p => p->Serializable.Tuple2StringInt.toString->Serializable.Tuple2StringInt.fromString)
    expect(decoded)->toEqual(samples->Array.map(p => Some(p)))
  })

  test("fromString returns None on invalid input", () => {
    expect((
      Serializable.Tuple2StringInt.fromString("no-delimiter"),
      Serializable.Tuple2StringInt.fromString("42"),
      Serializable.Tuple2StringInt.fromString("hello:abc"),
      Serializable.Tuple2StringInt.fromString("hello:12abc"),
      Serializable.Tuple2StringInt.fromString("hello:12.5"),
    ))->toEqual((None, None, None, None, None))
  })
})

describe("Serializable.Tuple3IntIntInt", () => {
  test("round-trips signed and boundary int triples", () => {
    let min = Int.Constants.minValue
    let max = Int.Constants.maxValue
    let samples = [(0, 0, 0), (-1, 2, -3), (min, 0, max)]
    let decoded = samples->Array.map(p => p->Serializable.Tuple3IntIntInt.toString->Serializable.Tuple3IntIntInt.fromString)
    expect(decoded)->toEqual(samples->Array.map(p => Some(p)))
  })

  test("fromString returns None on invalid input", () => {
    expect((
      Serializable.Tuple3IntIntInt.fromString("123"),
      Serializable.Tuple3IntIntInt.fromString("1,2"),
      Serializable.Tuple3IntIntInt.fromString("1,abc,3"),
      Serializable.Tuple3IntIntInt.fromString(""),
      Serializable.Tuple3IntIntInt.fromString("1,2,3,4"),
      Serializable.Tuple3IntIntInt.fromString("1x,2,3"),
    ))->toEqual((None, None, None, None, None, None))
  })
})
