@spice
type status = WAITING | PROCESSING | SUCCESS | FAIL

let encoderStatus = v =>
  switch v {
  | WAITING => JSON.String("waiting")
  | PROCESSING => JSON.String("processing")
  | SUCCESS => JSON.String("success")
  | FAIL => JSON.String("fail")
  }

let decoderStatus = json =>
  switch json {
  | JSON.String("waiting") => Ok(WAITING)
  | JSON.String("processing") => Ok(PROCESSING)
  | JSON.String("success") => Ok(SUCCESS)
  | JSON.String("fail") => Ok(FAIL)
  | JSON.String(s) => Error({Spice.path: "", message: "Unexpected status: " ++ s, value: json})
  | _ => Error({Spice.path: "", message: "Expected Json String", value: json})
  }

let codecStatus: Spice.codec<status> = (encoderStatus, decoderStatus)

@spice
type withCustomField = {
  id: int,
  status: @spice.codec(codecStatus) status,
}

// Custom codec wrapping a record type
type coords = {
  x: int,
  y: int,
}

let coordsCodec: Spice.codec<coords> = (
  c => JSON.Array([JSON.Number(Float.fromInt(c.x)), JSON.Number(Float.fromInt(c.y))]),
  j =>
    switch j {
    | JSON.Array([JSON.Number(x), JSON.Number(y)]) =>
      Ok({x: Int.fromFloat(x), y: Int.fromFloat(y)})
    | _ => Spice.error("Invalid coords", j)
    },
)

@spice
type location = {
  name: string,
  pos: @spice.codec(coordsCodec) coords,
  altPos?: @spice.codec(coordsCodec) coords,
}

// Custom codec using Spice.Codecs.magic
@spice
type withMagic = {raw: @spice.codec(Spice.Codecs.magic) string}
