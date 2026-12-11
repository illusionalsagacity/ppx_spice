open Ast_406
open Asttypes
open Parsetree

module Const = struct
  let int i = Pconst_integer (string_of_int i, None)
  let string ?quotation_delimiter s = Pconst_string (s, quotation_delimiter)
end

module Attr = struct
  let mk name payload : attribute = (name, payload)
end

module Typ = struct
  let mk ?(loc = Location.none) ?(attrs = []) desc : core_type =
    { ptyp_desc = desc; ptyp_loc = loc; ptyp_attributes = attrs }

  let var ?loc ?attrs name = mk ?loc ?attrs (Ptyp_var name)
  let arrow ?loc ?attrs lbl a b = mk ?loc ?attrs (Ptyp_arrow (lbl, a, b))
  let constr ?loc ?attrs lid args = mk ?loc ?attrs (Ptyp_constr (lid, args))
  let variant ?loc ?attrs fields closed labels =
    mk ?loc ?attrs (Ptyp_variant (fields, closed, labels))
end

module Rf = struct
  let tag label has_const types : row_field =
    Rtag (label, [], has_const, types)
end

module Pat = struct
  let mk ?(loc = Location.none) ?(attrs = []) desc : pattern =
    { ppat_desc = desc; ppat_loc = loc; ppat_attributes = attrs }

  let any ?loc ?attrs () = mk ?loc ?attrs Ppat_any
  let var ?loc ?attrs name = mk ?loc ?attrs (Ppat_var name)
  let constant ?loc ?attrs c = mk ?loc ?attrs (Ppat_constant c)
  let tuple ?loc ?attrs ps = mk ?loc ?attrs (Ppat_tuple ps)
  let construct ?loc ?attrs lid arg = mk ?loc ?attrs (Ppat_construct (lid, arg))
  let array ?loc ?attrs ps = mk ?loc ?attrs (Ppat_array ps)
  let constraint_ ?loc ?attrs p t = mk ?loc ?attrs (Ppat_constraint (p, t))
end

module Exp = struct
  let mk ?(loc = Location.none) ?(attrs = []) desc : expression =
    { pexp_desc = desc; pexp_loc = loc; pexp_attributes = attrs }

  let ident ?loc ?attrs lid = mk ?loc ?attrs (Pexp_ident lid)
  let constant ?loc ?attrs c = mk ?loc ?attrs (Pexp_constant c)
  let let_ ?loc ?attrs rf vbs body = mk ?loc ?attrs (Pexp_let (rf, vbs, body))
  let fun_ ?loc ?attrs lbl def pat body =
    mk ?loc ?attrs (Pexp_fun (lbl, def, pat, body))
  let apply ?loc ?attrs fn args = mk ?loc ?attrs (Pexp_apply (fn, args))
  let match_ ?loc ?attrs expr cases = mk ?loc ?attrs (Pexp_match (expr, cases))
  let tuple ?loc ?attrs es = mk ?loc ?attrs (Pexp_tuple es)
  let construct ?loc ?attrs lid arg = mk ?loc ?attrs (Pexp_construct (lid, arg))
  let variant ?loc ?attrs lbl arg = mk ?loc ?attrs (Pexp_variant (lbl, arg))
  let record ?loc ?attrs fields with_e =
    mk ?loc ?attrs (Pexp_record (fields, with_e))
  let field ?loc ?attrs e lid = mk ?loc ?attrs (Pexp_field (e, lid))
  let array ?loc ?attrs es = mk ?loc ?attrs (Pexp_array es)
  let ifthenelse ?loc ?attrs cond then_ else_ =
    mk ?loc ?attrs (Pexp_ifthenelse (cond, then_, else_))
  let sequence ?loc ?attrs e1 e2 = mk ?loc ?attrs (Pexp_sequence (e1, e2))
  let constraint_ ?loc ?attrs e t = mk ?loc ?attrs (Pexp_constraint (e, t))
  let case ?guard pc_lhs pc_rhs : case = { pc_lhs; pc_guard = guard; pc_rhs }
end

module Vb = struct
  let mk ?(loc = Location.none) ?(attrs = []) pat expr : value_binding =
    { pvb_pat = pat; pvb_expr = expr; pvb_attributes = attrs; pvb_loc = loc }
end

module Val = struct
  let mk ?(loc = Location.none) ?(attrs = []) ?(prim = []) name typ :
      value_description =
    {
      pval_name = name;
      pval_type = typ;
      pval_prim = prim;
      pval_attributes = attrs;
      pval_loc = loc;
    }
end

module Str = struct
  let mk ?(loc = Location.none) desc : structure_item =
    { pstr_desc = desc; pstr_loc = loc }

  let eval ?loc ?(attrs = []) e = mk ?loc (Pstr_eval (e, attrs))
  let value ?loc rf vbs = mk ?loc (Pstr_value (rf, vbs))

  let error loc msg =
    let payload =
      PStr [ eval ~loc (Exp.constant ~loc (Const.string msg)) ]
    in
    mk ~loc (Pstr_extension (({ txt = "ocaml.error"; loc }, payload), []))
end

module Sig = struct
  let mk ?(loc = Location.none) desc : signature_item =
    { psig_desc = desc; psig_loc = loc }

  let value ?loc vd = mk ?loc (Psig_value vd)

  let error loc msg =
    let payload =
      PStr [ Str.eval ~loc (Exp.constant ~loc (Const.string msg)) ]
    in
    mk ~loc (Psig_extension (({ txt = "ocaml.error"; loc }, payload), []))
end
