open Ast_406
open Asttypes
open Ast_helper
open Utils

let generate_encoder composite_encoders =
  let arr_exp =
    composite_encoders
    |> List.mapi (fun i e ->
           let v_exp = make_ident_expr ("v" ^ string_of_int i) in
           apply1_uapp e v_exp)
    |> Exp.array
  in
  let deconstructor_pattern =
    composite_encoders
    |> List.mapi (fun i _ -> Pat.var (mknoloc ("v" ^ string_of_int i)))
    |> Pat.tuple
  in
  let return_exp =
    Exp.constraint_ (Exp.construct lid_js_json_array (Some arr_exp)) ctyp_json_t
  in
  Utils.expr_func ~arity:1
    (Exp.fun_ Nolabel None deconstructor_pattern return_exp)

(* O(n) sequential nested decoder - avoids O(2^n) tuple pattern-match blowup
   and short-circuits immediately on first element failure *)
let generate_decode_switch composite_decoders =
  let num_args = List.length composite_decoders in
  let ok_expr =
    let elems =
      List.init num_args (fun i -> make_ident_expr ("r" ^ string_of_int i))
    in
    exp_ok (Exp.tuple elems)
  in
  let indexed = List.mapi (fun i d -> (i, d)) composite_decoders in
  List.fold_right
    (fun (i, d) acc ->
      let v_ident = make_ident_expr ("v" ^ string_of_int i) in
      let r_pat = Pat.var (mknoloc ("r" ^ string_of_int i)) in
      let err_rhs =
        exp_error
          (Exp.record
             [ (lid_path, concat_expr (index_const i) exp_e_path) ]
             (Some exp_e))
      in
      Exp.match_ (apply1_uapp d v_ident)
        [ Exp.case (pat_ok r_pat) acc; Exp.case pat_error_e err_rhs ])
    indexed ok_expr

let generate_decoder composite_decoders =
  let json_pat = Pat.var (mknoloc "json") in
  let json_exp = Exp.ident (mknoloc (Longident.Lident "json")) in
  let match_arr_pattern =
    composite_decoders
    |> List.mapi (fun i _ -> Pat.var (mknoloc ("v" ^ string_of_int i)))
    |> Pat.array
  in
  let outer_switch =
    Exp.match_
      (Exp.constraint_ json_exp ctyp_json_t)
      [
        Exp.case
          (Pat.construct lid_js_json_array (Some match_arr_pattern))
          (generate_decode_switch composite_decoders);
        Exp.case
          (Pat.construct lid_js_json_array (Some pat_any))
          (spice_error_expr (str_expr "Incorrect cardinality") json_exp);
        Exp.case pat_any (spice_error_expr (str_expr "Not a tuple") json_exp);
      ]
  in
  Utils.expr_func ~arity:1 (Exp.fun_ Nolabel None json_pat outer_switch)
