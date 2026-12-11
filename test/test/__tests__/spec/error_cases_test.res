open Zora

let testEqual = (t, name, lhs, rhs) =>
  t->test(name, async t => {
    t->equal(lhs, rhs, name)
  })

zoraBlock("record decode error cases", t => {
  let notObj = JSON.String("nope")
  t->testEqual(
    "non-object returns Not an object",
    notObj->Records.t_decode,
    Error({path: "", message: "Not an object", value: notObj}),
  )

  let missingField = JSON.Object(dict{"spice-label": JSON.String("ok")})
  t->testEqual(
    "missing required field includes path and message",
    missingField->Records.t_decode,
    Error({path: ".spice-value", message: "spice-value missing", value: missingField}),
  )

  let wrongFieldType = JSON.Object(
    dict{"spice-label": JSON.String("ok"), "spice-value": JSON.String("bad")},
  )
  t->testEqual(
    "wrong field type includes path and offending value",
    wrongFieldType->Records.t_decode,
    Error({path: ".spice-value", message: "Not a number", value: JSON.String("bad")}),
  )
})

zoraBlock("variant decode error cases", t => {
  let notArr = JSON.String("One1")
  t->testEqual(
    "non-array returns Not a variant",
    notArr->Variants.t1_decode,
    Error({path: "", message: "Not a variant", value: notArr}),
  )

  let emptyArr = JSON.Array([])
  t->testEqual(
    "empty array returns Expected variant, found empty array",
    emptyArr->Variants.t1_decode,
    Error({path: "", message: "Expected variant, found empty array", value: emptyArr}),
  )

  let badCtor = JSON.Array([JSON.String("Unknown")])
  t->testEqual(
    "unknown constructor",
    badCtor->Variants.t1_decode,
    Error({path: "", message: "Invalid variant constructor", value: JSON.String("Unknown")}),
  )

  let badArity = JSON.Array([JSON.String("One1"), JSON.Number(1.0)])
  t->testEqual(
    "wrong arity",
    badArity->Variants.t1_decode,
    Error({path: "", message: "Invalid number of arguments to variant constructor", value: badArity}),
  )

  let badSecondArg = JSON.Array([
    JSON.String("WithArgs"),
    JSON.Number(1.0),
    JSON.Boolean(true),
  ])
  t->testEqual(
    "second variant arg error path is [2]",
    badSecondArg->Variants.withArgs_decode,
    Error({path: "[2]", message: "Not a string", value: JSON.Boolean(true)}),
  )

  t->testEqual(
    "@spice.as unmatched string",
    JSON.String("nope")->Variants.t_decode,
    Error({path: "", message: "Not matched", value: JSON.String("nope")}),
  )

  t->testEqual(
    "@spice.as unmatched number",
    JSON.Number(99.0)->Variants.t_decode,
    Error({path: "", message: "Not matched", value: JSON.Number(99.0)}),
  )

  t->testEqual(
    "@spice.as wrong json type",
    JSON.Boolean(false)->Variants.t_decode,
    Error({path: "", message: "Not a JSONString", value: JSON.Boolean(false)}),
  )
})

zoraBlock("polyvariant decode error cases", t => {
  let notArr = JSON.Number(1.0)
  t->testEqual(
    "non-array returns Not a polyvariant",
    notArr->Polyvariants.t1_decode,
    Error({path: "", message: "Not a polyvariant", value: notArr}),
  )

  let emptyArr = JSON.Array([])
  t->testEqual(
    "empty array returns Expected polyvariant, found empty array",
    emptyArr->Polyvariants.t1_decode,
    Error({path: "", message: "Expected polyvariant, found empty array", value: emptyArr}),
  )

  let badCtor = JSON.Array([JSON.String("nope")])
  t->testEqual(
    "unknown polyvariant constructor",
    badCtor->Polyvariants.t1_decode,
    Error({
      path: "",
      message: "Invalid polymorphic variant constructor",
      value: JSON.String("nope"),
    }),
  )

  let badArity = JSON.Array([JSON.String("one"), JSON.String("extra")])
  t->testEqual(
    "wrong polyvariant arity",
    badArity->Polyvariants.t1_decode,
    Error({
      path: "",
      message: "Invalid number of arguments to polyvariant constructor",
      value: badArity,
    }),
  )

  let badSecondArg = JSON.Array([
    JSON.String("WithArgs"),
    JSON.Number(1.0),
    JSON.Null,
  ])
  t->testEqual(
    "second polyvariant arg error path is [2]",
    badSecondArg->Polyvariants.withArgs_decode,
    Error({path: "[2]", message: "Not a string", value: JSON.Null}),
  )

  t->testEqual(
    "@spice.as polyvariant unmatched string",
    JSON.String("nope")->Polyvariants.t_decode,
    Error({path: "", message: "Not matched", value: JSON.String("nope")}),
  )

  t->testEqual(
    "@spice.as polyvariant unmatched number",
    JSON.Number(99.0)->Polyvariants.t2_decode,
    Error({path: "", message: "Not matched", value: JSON.Number(99.0)}),
  )

  t->testEqual(
    "@spice.as polyvariant wrong json type",
    JSON.Null->Polyvariants.t_decode,
    Error({path: "", message: "Not a JSONString", value: JSON.Null}),
  )
})
