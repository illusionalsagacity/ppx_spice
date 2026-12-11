open Zora

let testEqual = (t, name, lhs, rhs) =>
  t->test(name, async t => {
    t->equal(lhs, rhs, name)
  })

zoraBlock("tuples encode and decode", t => {
  let p: Tuples.pair = ("hello", 42)
  let pJson = JSON.Array([JSON.String("hello"), JSON.Number(42.0)])
  t->testEqual("encode pair", p->Tuples.pair_encode, pJson)
  t->testEqual("decode pair", pJson->Tuples.pair_decode, Ok(p))

  let tr: Tuples.triple = ("ok", 7, true)
  let trJson = JSON.Array([JSON.String("ok"), JSON.Number(7.0), JSON.Boolean(true)])
  t->testEqual("encode triple", tr->Tuples.triple_encode, trJson)
  t->testEqual("decode triple", trJson->Tuples.triple_decode, Ok(tr))

  let n: Tuples.nested = (("a", 1), [true, false])
  let nJson = JSON.Array([
    JSON.Array([JSON.String("a"), JSON.Number(1.0)]),
    JSON.Array([JSON.Boolean(true), JSON.Boolean(false)]),
  ])
  t->testEqual("encode nested tuple", n->Tuples.nested_encode, nJson)
  t->testEqual("decode nested tuple", nJson->Tuples.nested_decode, Ok(n))

  let wr: Tuples.withRecord = (10, {id: 1, name: "alice"})
  let wrJson = JSON.Array([
    JSON.Number(10.0),
    JSON.Object(dict{"id": JSON.Number(1.0), "name": JSON.String("alice")}),
  ])
  t->testEqual("encode tuple with record", wr->Tuples.withRecord_encode, wrJson)
  t->testEqual("decode tuple with record", wrJson->Tuples.withRecord_decode, Ok(wr))

  let rwt: Tuples.recordWithTuple = {label: "origin", coords: (1.5, 2.5)}
  let rwtJson = JSON.Object(
    dict{
      "label": JSON.String("origin"),
      "coords": JSON.Array([JSON.Number(1.5), JSON.Number(2.5)]),
    },
  )
  t->testEqual("encode record with tuple", rwt->Tuples.recordWithTuple_encode, rwtJson)
  t->testEqual("decode record with tuple", rwtJson->Tuples.recordWithTuple_decode, Ok(rwt))

  let w: Tuples.wide10 = (1, 2, 3, 4, 5, 6, 7, 8, 9, 10)
  let wJson = JSON.Array([
    JSON.Number(1.0),
    JSON.Number(2.0),
    JSON.Number(3.0),
    JSON.Number(4.0),
    JSON.Number(5.0),
    JSON.Number(6.0),
    JSON.Number(7.0),
    JSON.Number(8.0),
    JSON.Number(9.0),
    JSON.Number(10.0),
  ])
  t->testEqual("encode wide10 tuple", w->Tuples.wide10_encode, wJson)
  t->testEqual("decode wide10 tuple", wJson->Tuples.wide10_decode, Ok(w))
})

zoraBlock("tuples decode error cases", t => {
  let nonArr = JSON.String("nope")
  t->testEqual(
    "non-array returns Not a tuple",
    nonArr->Tuples.pair_decode,
    Error({path: "", message: "Not a tuple", value: nonArr}),
  )

  let badLen = JSON.Array([JSON.String("only-one")])
  t->testEqual(
    "wrong cardinality",
    badLen->Tuples.pair_decode,
    Error({path: "", message: "Incorrect cardinality", value: badLen}),
  )

  let badFirst = JSON.Array([JSON.Number(1.0), JSON.Number(2.0)])
  t->testEqual(
    "first element error path is [0]",
    badFirst->Tuples.pair_decode,
    Error({path: "[0]", message: "Not a string", value: JSON.Number(1.0)}),
  )

  let badSecond = JSON.Array([JSON.String("ok"), JSON.String("not-int")])
  t->testEqual(
    "second element error path is [1]",
    badSecond->Tuples.pair_decode,
    Error({path: "[1]", message: "Not a number", value: JSON.String("not-int")}),
  )

  let badNested = JSON.Array([
    JSON.Number(10.0),
    JSON.Object(dict{"id": JSON.Number(1.0), "name": JSON.Number(99.0)}),
  ])
  t->testEqual(
    "nested record error path inside tuple",
    badNested->Tuples.withRecord_decode,
    Error({path: "[1].name", message: "Not a string", value: JSON.Number(99.0)}),
  )
})
