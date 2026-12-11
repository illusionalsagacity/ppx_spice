open Ast_406

val map_type_decls :
  Asttypes.rec_flag ->
  Parsetree.type_declaration list ->
  Parsetree.structure_item option
