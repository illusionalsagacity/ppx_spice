type decodeError = {
  path: string,
  message: string,
  value: JSON.t,
}

type result<'a> = result<'a, decodeError>
type decoder<'a> = JSON.t => result<'a>
type encoder<'a> = 'a => JSON.t
type codec<'a> = (encoder<'a>, decoder<'a>)

@new external makeUnsafeArray: int => array<'a> = "Array"
@send external copyArray: array<'a> => array<'a> = "slice"
@set_index external setArrayUnsafe: (array<'a>, int, 'a) => unit = ""
@get_index external getDictUnsafe: (dict<'a>, string) => 'a = ""
@val external assignDict: (dict<'a>, dict<'a>) => dict<'a> = "Object.assign"
let copyDict = dict => assignDict(Dict.make(), dict)

let error = (~path=?, message, value) => {
  let path = switch path {
  | None => ""
  | Some(s) => s
  }
  Error({path, message, value})
}

let jsonToJson = (v: JSON.t): JSON.t => v
let jsonFromJson = (v: JSON.t) => Ok(v)

let stringToJson = (s): JSON.t => JSON.String(s)
let stringFromJson = j =>
  switch (j: JSON.t) {
  | JSON.String(s) => Ok(s)
  | _ => Error({path: "", message: "Not a string", value: j})
  }

let intToJson = (i): JSON.t => JSON.Number(Float.fromInt(i))
let intFromJson = j =>
  switch (j: JSON.t) {
  | JSON.Number(f) =>
    let i = Int.fromFloat(f)
    Float.fromInt(i) == f
      ? Ok(i)
      : Error({path: "", message: "Not an integer", value: j})
  | _ => Error({path: "", message: "Not a number", value: j})
  }

let bigintToJson = (i): JSON.t => JSON.Number(BigInt.toFloat(i))

let bigintFromJson = j =>
  switch (j: JSON.t) {
  | JSON.Number(n) =>
    switch BigInt.fromFloat(n) {
    | Some(v) => Ok(v)
    | None => error("Not a bigint", j)
    }
  | _ => error("Not a number", j)
  }

let floatToJson = (v): JSON.t => JSON.Number(v)
let floatFromJson = j =>
  switch (j: JSON.t) {
  | JSON.Number(f) => Ok(f)
  | _ => Error({path: "", message: "Not a number", value: j})
  }

let boolToJson = (v): JSON.t => JSON.Boolean(v)
let boolFromJson = j =>
  switch (j: JSON.t) {
  | JSON.Boolean(b) => Ok(b)
  | _ => Error({path: "", message: "Not a boolean", value: j})
  }

let unitToJson = (): JSON.t => JSON.Number(0.0)
let unitFromJson = _ => Ok()

let arrayToJson = (encoder, arr): JSON.t => JSON.Array(Array.map(arr, encoder))

let stringArrayToJson = (arr: array<string>): JSON.t => JSON.Array(Obj.magic(copyArray(arr)))
let intArrayToJson = (arr: array<int>): JSON.t => JSON.Array(Obj.magic(copyArray(arr)))
let floatArrayToJson = (arr: array<float>): JSON.t => JSON.Array(Obj.magic(copyArray(arr)))
let boolArrayToJson = (arr: array<bool>): JSON.t => JSON.Array(Obj.magic(copyArray(arr)))
let jsonArrayToJson = (arr: array<JSON.t>): JSON.t => JSON.Array(copyArray(arr))

let arrayFromJson = (decoder, json) =>
  switch (json: JSON.t) {
  | JSON.Array(arr) =>
    let len = Array.length(arr)
    let out = makeUnsafeArray(len)
    let i = ref(0)
    let err = ref(None)
    while i.contents < len {
      let idx = i.contents
      switch decoder(Array.getUnsafe(arr, idx)) {
      | Ok(v) =>
        setArrayUnsafe(out, idx, v)
        i.contents = idx + 1
      | Error({path} as e) =>
        err.contents = Some({...e, path: "[" ++ Int.toString(idx) ++ "]" ++ path})
        i.contents = len
      }
    }
    switch err.contents {
    | None => Ok(out)
    | Some(e) => Error(e)
    }
  | _ => Error({path: "", message: "Not an array", value: json})
  }

let stringArrayFromJson = (json): result<array<string>> =>
  switch (json: JSON.t) {
  | JSON.Array(arr) =>
    let len = Array.length(arr)
    let i = ref(0)
    let err = ref(None)
    while i.contents < len {
      let idx = i.contents
      let el = Array.getUnsafe(arr, idx)
      switch el {
      | JSON.String(_) => i.contents = idx + 1
      | _ =>
        err.contents = Some({
          path: "[" ++ Int.toString(idx) ++ "]",
          message: "Not a string",
          value: el,
        })
        i.contents = len
      }
    }
    switch err.contents {
    | None => Ok(Obj.magic(copyArray(arr)))
    | Some(e) => Error(e)
    }
  | _ => Error({path: "", message: "Not an array", value: json})
  }

let intArrayFromJson = (json): result<array<int>> =>
  switch (json: JSON.t) {
  | JSON.Array(arr) =>
    let len = Array.length(arr)
    let i = ref(0)
    let err = ref(None)
    while i.contents < len {
      let idx = i.contents
      let el = Array.getUnsafe(arr, idx)
      switch el {
      | JSON.Number(f) =>
        let n = Int.fromFloat(f)
        if Float.fromInt(n) == f {
          i.contents = idx + 1
        } else {
          err.contents = Some({
            path: "[" ++ Int.toString(idx) ++ "]",
            message: "Not an integer",
            value: el,
          })
          i.contents = len
        }
      | _ =>
        err.contents = Some({
          path: "[" ++ Int.toString(idx) ++ "]",
          message: "Not a number",
          value: el,
        })
        i.contents = len
      }
    }
    switch err.contents {
    | None => Ok(Obj.magic(copyArray(arr)))
    | Some(e) => Error(e)
    }
  | _ => Error({path: "", message: "Not an array", value: json})
  }

let floatArrayFromJson = (json): result<array<float>> =>
  switch (json: JSON.t) {
  | JSON.Array(arr) =>
    let len = Array.length(arr)
    let i = ref(0)
    let err = ref(None)
    while i.contents < len {
      let idx = i.contents
      let el = Array.getUnsafe(arr, idx)
      switch el {
      | JSON.Number(_) => i.contents = idx + 1
      | _ =>
        err.contents = Some({
          path: "[" ++ Int.toString(idx) ++ "]",
          message: "Not a number",
          value: el,
        })
        i.contents = len
      }
    }
    switch err.contents {
    | None => Ok(Obj.magic(copyArray(arr)))
    | Some(e) => Error(e)
    }
  | _ => Error({path: "", message: "Not an array", value: json})
  }

let boolArrayFromJson = (json): result<array<bool>> =>
  switch (json: JSON.t) {
  | JSON.Array(arr) =>
    let len = Array.length(arr)
    let i = ref(0)
    let err = ref(None)
    while i.contents < len {
      let idx = i.contents
      let el = Array.getUnsafe(arr, idx)
      switch el {
      | JSON.Boolean(_) => i.contents = idx + 1
      | _ =>
        err.contents = Some({
          path: "[" ++ Int.toString(idx) ++ "]",
          message: "Not a boolean",
          value: el,
        })
        i.contents = len
      }
    }
    switch err.contents {
    | None => Ok(Obj.magic(copyArray(arr)))
    | Some(e) => Error(e)
    }
  | _ => Error({path: "", message: "Not an array", value: json})
  }

let listToJson = (encoder, list): JSON.t => {
  let out = []
  let curr = ref(list)
  while curr.contents != list{} {
    switch curr.contents {
    | list{hd, ...tl} =>
      Array.push(out, encoder(hd))
      curr.contents = tl
    | list{} => ()
    }
  }
  JSON.Array(out)
}

let listFromJson = (decoder, json) =>
  switch arrayFromJson(decoder, json) {
  | Ok(arr) => Ok(List.fromArray(arr))
  | Error(_) as err => err
  }

let filterOptional = arr => {
  let len = Array.length(arr)
  let out = []
  for i in 0 to len - 1 {
    let (k, v) = Array.getUnsafe(arr, i)
    switch v {
    | Some(val) => Array.push(out, (k, val))
    | None => ()
    }
  }
  out
}

let optionToJson = (encoder, opt): option<JSON.t> =>
  switch opt {
  | Some(x) => Some(encoder(x))
  | None => None
  }

let optionFromJson = (decoder, json) =>
  switch (json: JSON.t) {
  | JSON.Null => Ok(None)
  | _ =>
    switch decoder(json) {
    | Ok(v) => Ok(Some(v))
    | Error(_) as err => err
    }
  }

let nullToJson = (encoder, opt): JSON.t =>
  switch opt {
  | Null.Value(x) => encoder(x)
  | Null => JSON.Null
  }

let nullFromJson = (decoder, json) =>
  switch (json: JSON.t) {
  | JSON.Null => Ok(Null.Null)
  | _ => (Obj.magic(decoder(json)): result<Null.t<'a>>)
  }

let resultToJson = (okEncoder, errorEncoder, result): JSON.t => JSON.Array(
  switch result {
  | Ok(v) => [JSON.String("Ok"), okEncoder(v)]
  | Error(e) => [JSON.String("Error"), errorEncoder(e)]
  },
)

let resultFromJson = (okDecoder, errorDecoder, json) =>
  switch (json: JSON.t) {
  | JSON.Array([variantConstructorId, payload]) =>
    switch variantConstructorId {
    | JSON.String("Ok") =>
      switch okDecoder(payload) {
      | Ok(v) => Ok(Ok(v))
      | Error(_) as err => err
      }

    | JSON.String("Error") =>
      switch errorDecoder(payload) {
      | Ok(v) => Ok(Error(v))
      | Error(_) as err => err
      }

    | JSON.String(_) => error("Expected either \"Ok\" or \"Error\"", variantConstructorId)
    | _ => error("Not a string", variantConstructorId)
    }
  | JSON.Array(_) => error("Expected exactly 2 values in array", json)
  | _ => error("Not an array", json)
  }

let dictToJson = (encoder, dict): JSON.t => JSON.Object(Dict.mapValues(dict, encoder))

let stringDictToJson = (dict: dict<string>): JSON.t => JSON.Object(Obj.magic(copyDict(dict)))
let intDictToJson = (dict: dict<int>): JSON.t => JSON.Object(Obj.magic(copyDict(dict)))
let floatDictToJson = (dict: dict<float>): JSON.t => JSON.Object(Obj.magic(copyDict(dict)))
let boolDictToJson = (dict: dict<bool>): JSON.t => JSON.Object(Obj.magic(copyDict(dict)))
let jsonDictToJson = (dict: dict<JSON.t>): JSON.t => JSON.Object(copyDict(dict))

let dictFromJson = (decoder, json) =>
  switch (json: JSON.t) {
  | JSON.Object(dict) =>
    let keys = Dict.keysToArray(dict)
    let len = Array.length(keys)
    let out = Dict.make()
    let i = ref(0)
    let err = ref(None)
    while i.contents < len {
      let idx = i.contents
      let key = Array.getUnsafe(keys, idx)
      switch decoder(getDictUnsafe(dict, key)) {
      | Ok(v) =>
        Dict.set(out, key, v)
        i.contents = idx + 1
      | Error({path} as e) =>
        err.contents = Some({...e, path: "." ++ key ++ path})
        i.contents = len
      }
    }
    switch err.contents {
    | None => Ok(out)
    | Some(e) => Error(e)
    }
  | _ => Error({path: "", message: "Not a dict", value: json})
  }

let stringDictFromJson = (json): result<dict<string>> =>
  switch (json: JSON.t) {
  | JSON.Object(dict) =>
    let keys = Dict.keysToArray(dict)
    let len = Array.length(keys)
    let i = ref(0)
    let err = ref(None)
    while i.contents < len {
      let idx = i.contents
      let key = Array.getUnsafe(keys, idx)
      let el = getDictUnsafe(dict, key)
      switch el {
      | JSON.String(_) => i.contents = idx + 1
      | _ =>
        err.contents = Some({path: "." ++ key, message: "Not a string", value: el})
        i.contents = len
      }
    }
    switch err.contents {
    | None => Ok(Obj.magic(copyDict(dict)))
    | Some(e) => Error(e)
    }
  | _ => Error({path: "", message: "Not a dict", value: json})
  }

let intDictFromJson = (json): result<dict<int>> =>
  switch (json: JSON.t) {
  | JSON.Object(dict) =>
    let keys = Dict.keysToArray(dict)
    let len = Array.length(keys)
    let i = ref(0)
    let err = ref(None)
    while i.contents < len {
      let idx = i.contents
      let key = Array.getUnsafe(keys, idx)
      let el = getDictUnsafe(dict, key)
      switch el {
      | JSON.Number(f) =>
        let n = Int.fromFloat(f)
        if Float.fromInt(n) == f {
          i.contents = idx + 1
        } else {
          err.contents = Some({path: "." ++ key, message: "Not an integer", value: el})
          i.contents = len
        }
      | _ =>
        err.contents = Some({path: "." ++ key, message: "Not a number", value: el})
        i.contents = len
      }
    }
    switch err.contents {
    | None => Ok(Obj.magic(copyDict(dict)))
    | Some(e) => Error(e)
    }
  | _ => Error({path: "", message: "Not a dict", value: json})
  }

let floatDictFromJson = (json): result<dict<float>> =>
  switch (json: JSON.t) {
  | JSON.Object(dict) =>
    let keys = Dict.keysToArray(dict)
    let len = Array.length(keys)
    let i = ref(0)
    let err = ref(None)
    while i.contents < len {
      let idx = i.contents
      let key = Array.getUnsafe(keys, idx)
      let el = getDictUnsafe(dict, key)
      switch el {
      | JSON.Number(_) => i.contents = idx + 1
      | _ =>
        err.contents = Some({path: "." ++ key, message: "Not a number", value: el})
        i.contents = len
      }
    }
    switch err.contents {
    | None => Ok(Obj.magic(copyDict(dict)))
    | Some(e) => Error(e)
    }
  | _ => Error({path: "", message: "Not a dict", value: json})
  }

let boolDictFromJson = (json): result<dict<bool>> =>
  switch (json: JSON.t) {
  | JSON.Object(dict) =>
    let keys = Dict.keysToArray(dict)
    let len = Array.length(keys)
    let i = ref(0)
    let err = ref(None)
    while i.contents < len {
      let idx = i.contents
      let key = Array.getUnsafe(keys, idx)
      let el = getDictUnsafe(dict, key)
      switch el {
      | JSON.Boolean(_) => i.contents = idx + 1
      | _ =>
        err.contents = Some({path: "." ++ key, message: "Not a boolean", value: el})
        i.contents = len
      }
    }
    switch err.contents {
    | None => Ok(Obj.magic(copyDict(dict)))
    | Some(e) => Error(e)
    }
  | _ => Error({path: "", message: "Not a dict", value: json})
  }

module Codecs = {
  include Spice_Codecs
  let string = (stringToJson, stringFromJson)
  let int = (intToJson, intFromJson)
  let bigint = (bigintToJson, bigintFromJson)
  let float = (floatToJson, floatFromJson)
  let bool = (boolToJson, boolFromJson)
  let array = (arrayToJson, arrayFromJson)
  let list = (listToJson, listFromJson)
  let option = (optionToJson, optionFromJson)
  let unit = (unitToJson, unitFromJson)
}
