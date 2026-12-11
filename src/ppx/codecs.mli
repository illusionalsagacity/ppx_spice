open Ast_406

val generate_codecs :
  Utils.generator_settings ->
  Parsetree.core_type ->
  Parsetree.expression option * Parsetree.expression option
