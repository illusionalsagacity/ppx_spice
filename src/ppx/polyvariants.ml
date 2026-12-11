open Ast_406
open Asttypes
open Parsetree
open Ast_helper
open Utils

type parsed_field = {
  name : string;
  alias : expression;
  has_attr_as : bool;
  row_field : row_field;
}

let exp_json_arr = Exp.ident (mknoloc (Longident.Lident "json_arr"))
let pat_json_arr = Pat.var (mknoloc "json_arr")
let exp_str_or_num = Exp.ident (mknoloc (Longident.Lident "str_or_num"))
let pat_str_or_num = Pat.var (mknoloc "str_or_num")
let pat_err_alias = Pat.mk (Ppat_alias (Pat.construct lid_error (Some pat_any), mknoloc "err"))
let exp_err = Exp.ident (mknoloc (Longident.Lident "err"))

let get_args_from_polyvars ~loc core_types =
  match core_types with
  | [] -> []
  | [ core_type ] -> (
      match core_type.ptyp_desc with
      | Ptyp_tuple core_types -> core_types
      | _ -> [ core_type ])
  | _ ->
      fail loc
        "This error shoudn't happen, means that the AST of your polyvariant is \
         wrong"

let generate_encoder_case unboxed has_attr_as
    { name; alias = constructor_expr; row_field; _ } =
  match row_field with
  | Rtag ({ loc; _ }, _attributes, _, core_types) ->
      let json_expr =
        match constructor_expr with
        | { pexp_desc = Pexp_constant const; pexp_loc; _ } -> (
            match const with
            | Pconst_string _ ->
                Exp.construct lid_json_string (Some constructor_expr)
            | Pconst_float _ ->
                Exp.construct lid_json_number (Some constructor_expr)
            | _ -> fail pexp_loc "cannot find a name??")
        | { pexp_loc; _ } -> fail pexp_loc "cannot find a name??"
      in
      let args = get_args_from_polyvars ~loc core_types in
      let lhs_vars =
        match args with
        | [] -> None
        | [ _ ] -> Some (Pat.var (mknoloc "v0"))
        | _ ->
            args
            |> List.mapi (fun i _ ->
                   mkloc ("v" ^ string_of_int i) loc |> Pat.var)
            |> Pat.tuple
            |> Option.some
      in
      let encode_arg loc arg v_ident =
        match Codecs.classify_primitive arg with
        | Some prim -> Codecs.inline_encode_expr prim v_ident
        | None ->
            let encoder, _ = Codecs.generate_codecs Utils.encode_only arg in
            Exp.apply ~loc (Option.get encoder) [ (Nolabel, v_ident) ]
      in
      let rhs =
        if unboxed then
          match args with
          | [ arg ] -> encode_arg loc arg (make_ident_expr "v0")
          | _ -> fail loc "Expected exactly one type argument"
        else if has_attr_as then json_expr
        else
          let arg_exprs =
            List.mapi
              (fun i arg ->
                encode_arg loc arg (make_ident_expr ("v" ^ string_of_int i)))
              args
          in
          Exp.construct lid_json_array (Some (Exp.array (json_expr :: arg_exprs)))
      in
      Exp.case (Pat.mk (Ppat_variant (name, lhs_vars))) rhs
  | Rinherit arg ->
      fail arg.ptyp_loc "This syntax is not yet implemented by spice"

(* O(n) sequential nested argument decoder - replaces O(2^n) tuple pattern match *)
let generate_arg_decoder args constructor_name =
  let num_args = List.length args in
  let ok_expr =
    let vals =
      List.init num_args (fun i -> make_ident_expr ("v" ^ string_of_int i))
      |> tuple_or_singleton Exp.tuple
    in
    exp_ok (Exp.variant constructor_name (Some vals))
  in
  let indexed = List.mapi (fun i arg -> (i, arg)) args in
  List.fold_right
    (fun (i, arg) acc ->
      let _, decoder = Codecs.generate_codecs Utils.decode_only arg in
      let elem = apply2 exp_array_get_unsafe exp_json_arr (int_expr (i + 1)) in
      let v_pat = Pat.var (mknoloc ("v" ^ string_of_int i)) in
      let err_rhs =
        exp_error
          (Exp.record
             [ (lid_path, concat_expr (index_const (i + 1)) exp_e_path) ]
             (Some exp_e))
      in
      Exp.match_
        (apply1 (Option.get decoder) elem)
        [ Exp.case pat_error_e err_rhs; Exp.case (pat_ok v_pat) acc ])
    indexed ok_expr

let generate_decoder_case = function
  | Rtag ({ txt; loc }, _, _, core_types) ->
      let args = get_args_from_polyvars ~loc core_types in
      let arg_len = int_expr (List.length args + 1) in
      let decoded =
        match args with
        | [] -> exp_ok (Exp.variant txt None)
        | _ -> generate_arg_decoder args txt
      in
      let cond =
        apply2 exp_phys_neq (apply1 exp_array_length exp_json_arr) arg_len
      in
      let rhs =
        Exp.ifthenelse cond
          (spice_error_expr
             (str_expr "Invalid number of arguments to polyvariant constructor")
             exp_v)
          (Some decoded)
      in
      Exp.case
        (Pat.construct lid_json_string
           (Some (Pat.constant (Pconst_string (txt, None)))))
        rhs
  | Rinherit core_type ->
      fail core_type.ptyp_loc "This syntax is not yet implemented by spice"

let generate_decoder_case_attr ~is_string { alias; row_field; _ } =
  match row_field with
  | Rtag ({ txt; loc }, _, _, core_types) -> (
      let const =
        if is_string then get_string_from_expression alias
        else get_float_from_expression alias
      in
      match (const, get_args_from_polyvars ~loc core_types) with
      | None, _ -> None
      | Some const, [] -> Some (Exp.case (Pat.constant const) (exp_ok (Exp.variant txt None)))
      | Some _, _ :: _ ->
          (* The @spice.as encoding drops the payload, so there is nothing to
             decode it from. *)
          fail loc "@spice.as cannot decode a constructor with arguments")
  | Rinherit core_type ->
      fail core_type.ptyp_loc "This syntax is not yet implemented by spice"

let generate_unboxed_decode = function
  | Rtag ({ txt; _ }, _, _, [ a ]) -> (
      let _, d = Codecs.generate_codecs Utils.decode_only a in
      match d with
      | Some d ->
          let constructor = Exp.construct (lid txt) (Some exp_v) in
          let body =
            Exp.match_ (apply1 d exp_v)
              [
                Exp.case (pat_ok pat_v) (exp_ok constructor);
                Exp.case pat_err_alias exp_err;
              ]
          in
          Some (Utils.expr_func ~arity:1 (Exp.fun_ Nolabel None pat_v body))
      | None -> None)
  | Rtag ({ loc; _ }, _, _, _) -> fail loc "Expected exactly one type argument"
  | Rinherit core_type ->
      fail core_type.ptyp_loc "This syntax is not yet implemented by spice"

let parse_decl row_field =
  match row_field with
  | Rtag ({ txt; loc }, attributes, _, _) ->
      let alias, has_attr_as =
        match get_attribute_by_name attributes "spice.as" with
        | Ok (Some attribute) -> (get_expression_from_payload attribute, true)
        | Ok None -> (str_expr ~delim:"*j" txt, false)
        | Error s -> fail loc s
      in
      { name = txt; alias; has_attr_as; row_field }
  | Rinherit core_type ->
      fail core_type.ptyp_loc "This syntax is not yet implemented by spice"

let generate_codecs { do_encode; do_decode } row_fields unboxed =
  let parsed_fields = List.map parse_decl row_fields in
  let has_attr_as =
    match List.partition (fun v -> v.has_attr_as) parsed_fields with
    | [], _ -> false
    | _, [] -> true
    | _, { row_field = Rtag ({ loc; _ }, _, _, _); _ } :: _ ->
        fail loc "Partial @spice.as usage is not allowed"
    | _, { row_field = Rinherit { ptyp_loc; _ }; _ } :: _ ->
        fail ptyp_loc "Partial @spice.as usage is not allowed"
  in
  let encoder =
    if do_encode then
      Some
        (Utils.expr_func ~arity:1
           (Exp.fun_ Nolabel None pat_v
              (Exp.match_ exp_v
                 (List.map
                    (generate_encoder_case unboxed has_attr_as)
                    parsed_fields))))
    else None
  in
  let decoder =
    if not do_decode then None
    else if unboxed then generate_unboxed_decode (List.hd row_fields)
    else if has_attr_as then (
      check_duplicate_as_aliases (List.map (fun d -> d.alias) parsed_fields);
      let not_matched = spice_error_expr (str_expr "Not matched") exp_v in
      let make_switch cases =
        match cases with
        | [] -> not_matched
        | _ -> Exp.match_ exp_str_or_num (cases @ [ Exp.case pat_any not_matched ])
      in
      let str_cases =
        List.filter_map
          (generate_decoder_case_attr ~is_string:true)
          parsed_fields
      in
      let num_cases =
        List.filter_map
          (generate_decoder_case_attr ~is_string:false)
          parsed_fields
      in
      let body =
        Exp.match_
          (Exp.constraint_ exp_v ctyp_json_t)
          [
            Exp.case
              (Pat.construct lid_json_string (Some pat_str_or_num))
              (make_switch str_cases);
            Exp.case
              (Pat.construct lid_json_number (Some pat_str_or_num))
              (make_switch num_cases);
            Exp.case pat_any (spice_error_expr (str_expr "Not a JSONString") exp_v);
          ]
      in
      Some (Utils.expr_func ~arity:1 (Exp.fun_ Nolabel None pat_v body)))
    else
      let decoder_default_case =
        Exp.case pat_any
          (spice_error_expr
             (str_expr "Invalid polymorphic variant constructor")
             (apply2 exp_array_get_unsafe exp_json_arr (int_expr 0)))
      in
      let decoder_switch =
        let cases = List.map generate_decoder_case row_fields in
        Exp.match_
          (apply2 exp_array_get_unsafe exp_json_arr (int_expr 0))
          (cases @ [ decoder_default_case ])
      in
      let body =
        Exp.match_
          (Exp.constraint_ exp_v ctyp_json_t)
          [
            Exp.case
              (Pat.construct lid_json_array (Some (Pat.array [])))
              (spice_error_expr
                 (str_expr "Expected polyvariant, found empty array")
                 exp_v);
            Exp.case
              (Pat.construct lid_json_array (Some pat_json_arr))
              decoder_switch;
            Exp.case pat_any
              (spice_error_expr (str_expr "Not a polyvariant") exp_v);
          ]
      in
      Some (Utils.expr_func ~arity:1 (Exp.fun_ Nolabel None pat_v body))
  in
  (encoder, decoder)
