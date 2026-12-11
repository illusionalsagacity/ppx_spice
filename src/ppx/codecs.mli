open Ast_406

type primitive_kind =
  | Prim_string
  | Prim_int
  | Prim_float
  | Prim_bool
  | Prim_json
  | Prim_unit

val classify_primitive : Parsetree.core_type -> primitive_kind option

val inline_encode_expr :
  primitive_kind -> Parsetree.expression -> Parsetree.expression

val generate_codecs :
  Utils.generator_settings ->
  Parsetree.core_type ->
  Parsetree.expression option * Parsetree.expression option
