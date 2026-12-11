open Zora

let testEqual = (t, name, lhs, rhs) =>
  t->test(name, async t => {
    t->equal(lhs, rhs, name)
  })

zoraBlock("@spice.codec on record fields", t => {
  let sample: CustomCodecs.withCustomField = {id: 1, status: SUCCESS}
  let sampleJson = JSON.Object(dict{"id": JSON.Number(1.0), "status": JSON.String("success")})

  t->testEqual("encode custom status", sample->CustomCodecs.withCustomField_encode, sampleJson)
  t->testEqual(
    "decode custom status",
    sampleJson->CustomCodecs.withCustomField_decode,
    Ok(sample),
  )

  let badJson = JSON.Object(dict{"id": JSON.Number(1.0), "status": JSON.String("unknown")})
  t->testEqual(
    "decode custom status error path",
    badJson->CustomCodecs.withCustomField_decode,
    Error({path: ".status", message: "Unexpected status: unknown", value: JSON.String("unknown")}),
  )
})

zoraBlock("@spice.codec on required and optional fields", t => {
  let loc1: CustomCodecs.location = {
    name: "home",
    pos: {x: 1, y: 2},
    altPos: {x: 3, y: 4},
  }
  let loc1Json = JSON.Object(
    dict{
      "name": JSON.String("home"),
      "pos": JSON.Array([JSON.Number(1.0), JSON.Number(2.0)]),
      "altPos": JSON.Array([JSON.Number(3.0), JSON.Number(4.0)]),
    },
  )
  t->testEqual("encode location with altPos", loc1->CustomCodecs.location_encode, loc1Json)
  t->testEqual("decode location with altPos", loc1Json->CustomCodecs.location_decode, Ok(loc1))

  let loc2: CustomCodecs.location = {name: "work", pos: {x: 5, y: 6}}
  let loc2Json = JSON.Object(
    dict{
      "name": JSON.String("work"),
      "pos": JSON.Array([JSON.Number(5.0), JSON.Number(6.0)]),
    },
  )
  t->testEqual("encode location without altPos", loc2->CustomCodecs.location_encode, loc2Json)
})

zoraBlock("@spice.codec with Spice.Codecs.magic", t => {
  let m: CustomCodecs.withMagic = {raw: "abc"}
  let mJson = JSON.Object(dict{"raw": JSON.String("abc")})
  t->testEqual("encode magic", m->CustomCodecs.withMagic_encode, mJson)
  t->testEqual("decode magic", mJson->CustomCodecs.withMagic_decode, Ok(m))
})
