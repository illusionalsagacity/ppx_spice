@@warning("-3")

open Zora

let testEqual = (t, name, lhs, rhs) =>
  t->test(name, async t => {
    t->equal(lhs, rhs, name)
  })

zoraBlock("@unboxed single-field record", t => {
  let u: EdgeCases.userId = {id: "u_123"}
  let json = JSON.String("u_123")
  t->testEqual("encode unboxed record", u->EdgeCases.userId_encode, json)
  t->testEqual("decode unboxed record", json->EdgeCases.userId_decode, Ok(u))
  t->testEqual(
    "decode unboxed record error",
    JSON.Number(5.0)->EdgeCases.userId_decode,
    Error({path: "", message: "Not a string", value: JSON.Number(5.0)}),
  )
})

zoraBlock("primitives and legacy Js aliases", t => {
  let raw = JSON.Object(dict{"any": JSON.Boolean(true)})
  let sample: EdgeCases.primitives = {
    items: list{1, 2, 3},
    u: (),
    rawJson: raw,
    legacyJson: raw,
    legacyNull: Js.Null.return("hi"),
    legacyDict: Js.Dict.fromArray([("k", 9)]),
  }
  let encoded = sample->EdgeCases.primitives_encode
  let decoded = encoded->EdgeCases.primitives_decode
  t->testEqual("roundtrip primitives", decoded, Ok(sample))

  let nullSample: EdgeCases.primitives = {
    ...sample,
    items: list{},
    legacyNull: Js.Null.empty,
  }
  t->testEqual(
    "roundtrip empty list and null",
    nullSample->EdgeCases.primitives_encode->EdgeCases.primitives_decode,
    Ok(nullSample),
  )
})

zoraBlock("computed @spice.key expression", t => {
  let sample: EdgeCases.computedKeyRecord = {value: "dyn"}
  let json = JSON.Object(dict{"computed-key": JSON.String("dyn")})
  t->testEqual("encode computed key", sample->EdgeCases.computedKeyRecord_encode, json)
  t->testEqual("decode computed key", json->EdgeCases.computedKeyRecord_decode, Ok(sample))
  t->testEqual(
    "decode computed key error path",
    JSON.Object(dict{"computed-key": JSON.Number(1.0)})->EdgeCases.computedKeyRecord_decode,
    Error({path: ".computed-key", message: "Not a string", value: JSON.Number(1.0)}),
  )
})

zoraBlock("recursive and mutually recursive types", t => {
  let tree: EdgeCases.tree = Node([Leaf(1), Node([Leaf(2), Leaf(3)])])
  let encoded = tree->EdgeCases.tree_encode
  t->testEqual("roundtrip recursive tree", encoded->EdgeCases.tree_decode, Ok(tree))

  let mutRec: EdgeCases.nodeA = {
    name: "root",
    child: Some({
      count: 2,
      back: Some({name: "leaf", child: None}),
    }),
  }
  let decoded = mutRec->EdgeCases.nodeA_encode->EdgeCases.nodeA_decode
  t->testEqual("roundtrip mutually recursive records", decoded, Ok(mutRec))
})

zoraBlock("multi-arg variants and polyvariants roundtrip", t => {
  let variants: array<EdgeCases.multiVariant> = [
    Empty,
    Single("hi"),
    Pair(42, true),
    Triple("a", 1, 2.5),
  ]
  variants->Array.forEachWithIndex((v, i) => {
    let decoded = v->EdgeCases.multiVariant_encode->EdgeCases.multiVariant_decode
    t->testEqual(`roundtrip multiVariant #${Int.toString(i)}`, decoded, Ok(v))
  })

  let polys: array<EdgeCases.multiPoly> = [
    #Empty,
    #Single("hi"),
    #Pair(42, true),
    #Triple("a", 1, 2.5),
  ]
  polys->Array.forEachWithIndex((v, i) => {
    let decoded = v->EdgeCases.multiPoly_encode->EdgeCases.multiPoly_decode
    t->testEqual(`roundtrip multiPoly #${Int.toString(i)}`, decoded, Ok(v))
  })
})

zoraBlock("nested modules, functors, include, local and packed modules", t => {
  let n: EdgeCases.Nested.inner = {flag: true}
  t->testEqual(
    "nested module roundtrip",
    n->EdgeCases.Nested.inner_encode->EdgeCases.Nested.inner_decode,
    Ok(n),
  )

  let d: EdgeCases.Nested.Deep.leaf = {x: 99}
  t->testEqual(
    "deep nested module roundtrip",
    d->EdgeCases.Nested.Deep.leaf_encode->EdgeCases.Nested.Deep.leaf_decode,
    Ok(d),
  )

  let tagged = EdgeCases.MyTagged.make(7)
  t->testEqual(
    "functor module roundtrip",
    tagged->EdgeCases.MyTagged.t_encode->EdgeCases.MyTagged.t_decode,
    Ok(tagged),
  )

  let inc: EdgeCases.includedType = {inc: "yes"}
  t->testEqual(
    "included module roundtrip",
    inc->EdgeCases.includedType_encode->EdgeCases.includedType_decode,
    Ok(inc),
  )

  t->testEqual("local module inside expression", EdgeCases.roundtripLocal(123), Ok(123))
  t->testEqual("first-class packed module", EdgeCases.roundtripPacked("hello"), Ok("hello"))
})

zoraBlock("field names matching generated binders", t => {
  let raw = JSON.Object(dict{"nested": JSON.Boolean(true)})
  let opt = JSON.Array([JSON.Number(1.0)])
  let sample: EdgeCases.shadowingFields = {
    v: "vee",
    dict: "dee",
    f: 1.5,
    raw,
    opt: Some(opt),
    count: 2,
    items: ["a"],
    label: Some("l"),
  }
  let json = JSON.Object(
    dict{
      "v": JSON.String("vee"),
      "dict": JSON.String("dee"),
      "f": JSON.Number(1.5),
      "raw": raw,
      "opt": opt,
      "count": JSON.Number(2.0),
      "items": JSON.Array([JSON.String("a")]),
      "label": JSON.String("l"),
    },
  )
  t->testEqual("encode", sample->EdgeCases.shadowingFields_encode, json)
  t->testEqual("decode keeps each field's own value", json->EdgeCases.shadowingFields_decode, Ok(sample))
})

zoraBlock("@spice.default vs explicit JSON null", t => {
  let omitted = JSON.Object(dict{})->EdgeCases.defaultVsNull_decode
  t->testEqual(
    "omitted keys use defaults",
    omitted,
    Ok({optWithDefault: Some("fallback"), reqWithDefault: 42}),
  )

  let explicitNull =
    JSON.Object(
      dict{"optWithDefault": JSON.Null, "reqWithDefault": JSON.Number(7.0)},
    )->EdgeCases.defaultVsNull_decode
  t->testEqual(
    "explicit null decodes option to None rather than default",
    explicitNull,
    Ok({optWithDefault: None, reqWithDefault: 7}),
  )
})

zoraBlock("non-@spice file with literal spice strings", t => {
  t->testEqual(
    "string literals preserved unchanged",
    NoSpiceWithLiteral.combine(),
    "spice:spice.encode:spice.decode",
  )
})
