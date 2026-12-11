open Ast_406
open Asttypes
open Parsetree
open Ast_helper
open Utils

(* Pre-allocated standard codec expressions *)
let exp_string_to_json = make_ident_expr "Spice.stringToJson"
let exp_string_from_json = make_ident_expr "Spice.stringFromJson"
let exp_int_to_json = make_ident_expr "Spice.intToJson"
let exp_int_from_json = make_ident_expr "Spice.intFromJson"
let exp_int64_to_json = make_ident_expr "Spice.int64ToJson"
let exp_int64_from_json = make_ident_expr "Spice.int64FromJson"
let exp_float_to_json = make_ident_expr "Spice.floatToJson"
let exp_float_from_json = make_ident_expr "Spice.floatFromJson"
let exp_bool_to_json = make_ident_expr "Spice.boolToJson"
let exp_bool_from_json = make_ident_expr "Spice.boolFromJson"
let exp_unit_to_json = make_ident_expr "Spice.unitToJson"
let exp_unit_from_json = make_ident_expr "Spice.unitFromJson"
let exp_array_to_json = make_ident_expr "Spice.arrayToJson"
let exp_array_from_json = make_ident_expr "Spice.arrayFromJson"
let exp_list_to_json = make_ident_expr "Spice.listToJson"
let exp_list_from_json = make_ident_expr "Spice.listFromJson"
let exp_option_to_json = make_ident_expr "Spice.optionToJson"
let exp_option_from_json = make_ident_expr "Spice.optionFromJson"
let exp_null_to_json = make_ident_expr "Spice.nullToJson"
let exp_null_from_json = make_ident_expr "Spice.nullFromJson"
let exp_result_to_json = make_ident_expr "Spice.resultToJson"
let exp_result_from_json = make_ident_expr "Spice.resultFromJson"
let exp_dict_to_json = make_ident_expr "Spice.dictToJson"
let exp_dict_from_json = make_ident_expr "Spice.dictFromJson"
let exp_json_id_encode = Utils.expr_func ~arity:1 (Exp.fun_ Nolabel None pat_v exp_v)
let exp_json_id_decode =
  Utils.expr_func ~arity:1 (Exp.fun_ Nolabel None pat_v (exp_ok exp_v))
let pat_e_wild = Pat.tuple [ Pat.var (mknoloc "e"); pat_any ]
let pat_wild_d = Pat.tuple [ pat_any; Pat.var (mknoloc "d") ]
let exp_d = Exp.ident (mknoloc (Longident.Lident "d"))

let rec parameterize_codecs type_args encoder_func decoder_func
    generator_settings =
  let sub_encoders, sub_decoders =
    type_args
    |> List.map (generate_codecs generator_settings)
    |> List.split
  in
  ( (match encoder_func with
    | None -> None
    | Some encoder_func ->
        sub_encoders
        |> List.map (fun e -> (Nolabel, Option.get e))
        |> Exp.apply ~attrs:attrs_partial_uapp encoder_func
        |> Option.some),
    match decoder_func with
    | None -> None
    | Some decoder_func ->
        sub_decoders
        |> List.map (fun e -> (Nolabel, Option.get e))
        |> Exp.apply ~attrs:attrs_partial_uapp decoder_func
        |> Option.some )

and generate_constr_codecs { do_encode; do_decode }
    { Location.txt = identifier; loc } =
  let open Longident in
  match identifier with
  | Lident "string" ->
      ( (if do_encode then Some exp_string_to_json else None),
        if do_decode then Some exp_string_from_json else None )
  | Lident "int" ->
      ( (if do_encode then Some exp_int_to_json else None),
        if do_decode then Some exp_int_from_json else None )
  | Lident "int64" ->
      ( (if do_encode then Some exp_int64_to_json else None),
        if do_decode then Some exp_int64_from_json else None )
  | Lident "float" ->
      ( (if do_encode then Some exp_float_to_json else None),
        if do_decode then Some exp_float_from_json else None )
  | Lident "bool" ->
      ( (if do_encode then Some exp_bool_to_json else None),
        if do_decode then Some exp_bool_from_json else None )
  | Lident "unit" ->
      ( (if do_encode then Some exp_unit_to_json else None),
        if do_decode then Some exp_unit_from_json else None )
  | Lident "array" ->
      ( (if do_encode then Some exp_array_to_json else None),
        if do_decode then Some exp_array_from_json else None )
  | Lident "list" ->
      ( (if do_encode then Some exp_list_to_json else None),
        if do_decode then Some exp_list_from_json else None )
  | Lident "option" ->
      ( (if do_encode then Some exp_option_to_json else None),
        if do_decode then Some exp_option_from_json else None )
  | Ldot (Lident "Js", "null")
  | Ldot (Ldot (Lident "Js", "Null"), "t")
  | Ldot (Lident "Null", "t") ->
      ( (if do_encode then Some exp_null_to_json else None),
        if do_decode then Some exp_null_from_json else None )
  | Ldot (Ldot (Lident "Belt", "Result"), "t") ->
      ( (if do_encode then Some exp_result_to_json else None),
        if do_decode then Some exp_result_from_json else None )
  | Ldot (Ldot (Lident "Js", "Dict"), "t") ->
      ( (if do_encode then Some exp_dict_to_json else None),
        if do_decode then Some exp_dict_from_json else None )
  | Ldot (Ldot (Lident "Js", "Json"), "t") ->
      ( (if do_encode then Some exp_json_id_encode else None),
        if do_decode then Some exp_json_id_decode else None )
  | Lident s ->
      ( (if do_encode then Some (make_ident_expr (s ^ encoder_func_suffix))
         else None),
        if do_decode then Some (make_ident_expr (s ^ decoder_func_suffix))
        else None )
  | Ldot (left, right) ->
      ( (if do_encode then
           Some
             (Exp.ident (mknoloc (Ldot (left, right ^ encoder_func_suffix))))
         else None),
        if do_decode then
          Some (Exp.ident (mknoloc (Ldot (left, right ^ decoder_func_suffix))))
        else None )
  | Lapply (_, _) -> fail loc "Lapply syntax not yet handled by spice"

and generate_codecs ({ do_encode; do_decode } as generator_settings)
    { ptyp_desc; ptyp_loc; ptyp_attributes } =
  match ptyp_desc with
  | Ptyp_any -> fail ptyp_loc "Can't generate codecs for `any` type"
  | Ptyp_arrow (_, _, _) ->
      fail ptyp_loc "Can't generate codecs for function type"
  | Ptyp_package _ -> fail ptyp_loc "Can't generate codecs for module type"
  | Ptyp_tuple types ->
      let composite_codecs =
        List.map (generate_codecs generator_settings) types
      in
      ( (if do_encode then
           Some
             (composite_codecs
             |> List.map (fun (e, _) -> Option.get e)
             |> Tuple.generate_encoder)
         else None),
        if do_decode then
          Some
            (composite_codecs
            |> List.map (fun (_, d) -> Option.get d)
            |> Tuple.generate_decoder)
        else None )
  | Ptyp_var s ->
      ( (if do_encode then Some (make_ident_expr (encoder_var_prefix ^ s))
         else None),
        if do_decode then Some (make_ident_expr (decoder_var_prefix ^ s))
        else None )
  | Ptyp_constr (constr, type_args) -> (
      let custom_codec = get_attribute_by_name ptyp_attributes "spice.codec" in
      let encode, decode =
        match custom_codec with
        | Ok None -> generate_constr_codecs generator_settings constr
        | Ok (Some attribute) ->
            let expr = get_expression_from_payload attribute in
            ( (if do_encode then
                 Some
                   (Exp.let_ Nonrecursive [ Vb.mk pat_e_wild expr ] exp_e)
               else None),
              if do_decode then
                Some (Exp.let_ Nonrecursive [ Vb.mk pat_wild_d expr ] exp_d)
              else None )
        | Error s -> fail ptyp_loc s
      in
      match type_args with
      | [] -> (encode, decode)
      | _ -> parameterize_codecs type_args encode decode generator_settings)
  | _ -> fail ptyp_loc "This syntax is not yet handled by spice"
