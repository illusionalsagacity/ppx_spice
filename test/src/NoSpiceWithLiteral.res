// File containing "spice", "spice.encode", "spice.decode" as plain string
// literals (NOT attributes), exercising the Tier-2 unchanged-AST fast path.
let tag1 = "spice"
let tag2 = "spice.encode"
let tag3 = "spice.decode"

let combine = () => tag1 ++ ":" ++ tag2 ++ ":" ++ tag3
