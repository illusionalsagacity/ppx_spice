@@warning("-3")

// @unboxed single-field record
@spice @unboxed
type userId = {id: string}

// Primitives and stdlib aliases: list, unit, JSON.t, Js.Json.t, Js.Null.t, Js.Dict.t
@spice
type primitives = {
  items: list<int>,
  u: unit,
  rawJson: JSON.t,
  legacyJson: Js.Json.t,
  legacyNull: Js.Null.t<string>,
  legacyDict: Js.Dict.t<int>,
}

// Computed @spice.key expression
let dynamicKey = "computed-key"

@spice
type computedKeyRecord = {@spice.key(dynamicKey) value: string}

// Recursive variant & mutually recursive records
@spice
type rec tree =
  | Leaf(int)
  | Node(array<tree>)

@spice
type rec nodeA = {
  name: string,
  child: option<nodeB>,
}
@spice
and nodeB = {
  count: int,
  back: option<nodeA>,
}

// Multi-argument variant & polyvariant
@spice
type multiVariant =
  | Empty
  | Single(string)
  | Pair(int, bool)
  | Triple(string, int, float)

@spice
type multiPoly = [
  | #Empty
  | #Single(string)
  | #Pair(int, bool)
  | #Triple(string, int, float)
]

// Nested module
module Nested = {
  @spice
  type inner = {flag: bool}

  module Deep = {
    @spice
    type leaf = {x: int}
  }
}

// Functor
module type HasTag = {
  let tag: string
}

module MakeTagged = (T: HasTag) => {
  @spice
  type t = {
    tag: string,
    payload: int,
  }

  let make = payload => {tag: T.tag, payload}
}

module MyTagged = MakeTagged({
  let tag = "v1"
})

// Included anonymous module
include {
  @spice
  type includedType = {inc: string}
}

// Local module inside expression
let roundtripLocal = (v: int) => {
  module Local = {
    @spice
    type t = {localVal: int}
  }
  let encoded = ({Local.localVal: v})->Local.t_encode
  switch encoded->Local.t_decode {
  | Ok({localVal}) => Ok(localVal)
  | Error(e) => Error(e)
  }
}

// First-class module (Pexp_pack)
module type CodecMod = {
  type t
  let make: string => t
  let toStr: t => string
  let t_encode: t => JSON.t
  let t_decode: JSON.t => Spice.result<t>
}

let packedMod: module(CodecMod) = module(
  {
    @spice
    type t = {msg: string}
    let make = msg => {msg: msg}
    let toStr = ({msg}) => msg
  }
)

let roundtripPacked = (s: string) => {
  module M = unpack(packedMod)
  let encoded = M.make(s)->M.t_encode
  switch encoded->M.t_decode {
  | Ok(v) => Ok(M.toStr(v))
  | Error(e) => Error(e)
  }
}

// Field names that match the decoder's internal binders
@spice
type shadowingFields = {
  v: string,
  dict: string,
  f: float,
  raw: JSON.t,
  opt: option<JSON.t>,
  count: int,
  items: array<string>,
  label: option<string>,
}

// Default vs null behavior on option/optional fields
@spice
type defaultVsNull = {
  @spice.default(Some("fallback")) optWithDefault: option<string>,
  @spice.default(42) reqWithDefault: int,
}
