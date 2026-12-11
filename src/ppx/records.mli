open Ast_406

val generate_codecs :
  Utils.generator_settings ->
  Parsetree.label_declaration list ->
  bool ->
  Parsetree.expression option * Parsetree.expression option
