@@warning("-3")

@spice @unboxed
type userId = {id: string}

@spice
type primitives = {
  items: list<int>,
  u: unit,
  rawJson: JSON.t,
  legacyJson: Js.Json.t,
  legacyNull: Js.Null.t<string>,
  legacyDict: Js.Dict.t<int>,
}

let dynamicKey: string

@spice
type computedKeyRecord = {@spice.key(dynamicKey) value: string}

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

module Nested: {
  @spice
  type inner = {flag: bool}

  module Deep: {
    @spice
    type leaf = {x: int}
  }
}

module type HasTag = {
  let tag: string
}

module MakeTagged: (T: HasTag) =>
{
  @spice
  type t = {
    tag: string,
    payload: int,
  }
  let make: int => t
}

module MyTagged: {
  @spice
  type t = {
    tag: string,
    payload: int,
  }
  let make: int => t
}

@spice
type includedType = {inc: string}

let roundtripLocal: int => Spice.result<int>
let roundtripPacked: string => Spice.result<string>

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

@spice
type defaultVsNull = {
  @spice.default(Some("fallback")) optWithDefault: option<string>,
  @spice.default(42) reqWithDefault: int,
}
