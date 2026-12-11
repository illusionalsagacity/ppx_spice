open Ast_406
open Asttypes
open Parsetree
open Ast_helper
open Utils

type primitive_kind =
  | Prim_string
  | Prim_int
  | Prim_float
  | Prim_bool
  | Prim_json
  | Prim_unit

(* Pre-allocated primitive and specialized collection codec expressions *)
let exp_json_to_json = make_ident_expr "Spice.jsonToJson"
let exp_json_from_json = make_ident_expr "Spice.jsonFromJson"
let exp_string_to_json = make_ident_expr "Spice.stringToJson"
let exp_string_from_json = make_ident_expr "Spice.stringFromJson"
let exp_int_to_json = make_ident_expr "Spice.intToJson"
let exp_int_from_json = make_ident_expr "Spice.intFromJson"
let exp_bigint_to_json = make_ident_expr "Spice.bigintToJson"
let exp_bigint_from_json = make_ident_expr "Spice.bigintFromJson"
let exp_float_to_json = make_ident_expr "Spice.floatToJson"
let exp_float_from_json = make_ident_expr "Spice.floatFromJson"
let exp_bool_to_json = make_ident_expr "Spice.boolToJson"
let exp_bool_from_json = make_ident_expr "Spice.boolFromJson"
let exp_unit_to_json = make_ident_expr "Spice.unitToJson"
let exp_unit_from_json = make_ident_expr "Spice.unitFromJson"
let exp_array_to_json = make_ident_expr "Spice.arrayToJson"
let exp_string_array_to_json = make_ident_expr "Spice.stringArrayToJson"
let exp_int_array_to_json = make_ident_expr "Spice.intArrayToJson"
let exp_float_array_to_json = make_ident_expr "Spice.floatArrayToJson"
let exp_bool_array_to_json = make_ident_expr "Spice.boolArrayToJson"
let exp_json_array_to_json = make_ident_expr "Spice.jsonArrayToJson"
let exp_array_from_json = make_ident_expr "Spice.arrayFromJson"
let exp_string_array_from_json = make_ident_expr "Spice.stringArrayFromJson"
let exp_int_array_from_json = make_ident_expr "Spice.intArrayFromJson"
let exp_float_array_from_json = make_ident_expr "Spice.floatArrayFromJson"
let exp_bool_array_from_json = make_ident_expr "Spice.boolArrayFromJson"
let exp_list_to_json = make_ident_expr "Spice.listToJson"
let exp_list_from_json = make_ident_expr "Spice.listFromJson"
let exp_option_to_json = make_ident_expr "Spice.optionToJson"
let exp_option_from_json = make_ident_expr "Spice.optionFromJson"
let exp_null_to_json = make_ident_expr "Spice.nullToJson"
let exp_null_from_json = make_ident_expr "Spice.nullFromJson"
let exp_result_to_json = make_ident_expr "Spice.resultToJson"
let exp_result_from_json = make_ident_expr "Spice.resultFromJson"
let exp_dict_to_json = make_ident_expr "Spice.dictToJson"
let exp_string_dict_to_json = make_ident_expr "Spice.stringDictToJson"
let exp_int_dict_to_json = make_ident_expr "Spice.intDictToJson"
let exp_float_dict_to_json = make_ident_expr "Spice.floatDictToJson"
let exp_bool_dict_to_json = make_ident_expr "Spice.boolDictToJson"
let exp_json_dict_to_json = make_ident_expr "Spice.jsonDictToJson"
let exp_dict_from_json = make_ident_expr "Spice.dictFromJson"
let exp_string_dict_from_json = make_ident_expr "Spice.stringDictFromJson"
let exp_int_dict_from_json = make_ident_expr "Spice.intDictFromJson"
let exp_float_dict_from_json = make_ident_expr "Spice.floatDictFromJson"
let exp_bool_dict_from_json = make_ident_expr "Spice.boolDictFromJson"
let exp_zero_float = Exp.constant (Pconst_float ("0.0", None))

let classify_primitive { ptyp_desc; ptyp_attributes; _ } =
  if has_spice_codec ptyp_attributes then None
  else
    match ptyp_desc with
    | Ptyp_constr ({ txt = Longident.Lident "string"; _ }, []) ->
        Some Prim_string
    | Ptyp_constr ({ txt = Longident.Lident "int"; _ }, []) -> Some Prim_int
    | Ptyp_constr ({ txt = Longident.Lident "float"; _ }, []) -> Some Prim_float
    | Ptyp_constr ({ txt = Longident.Lident "bool"; _ }, []) -> Some Prim_bool
    | Ptyp_constr ({ txt = Longident.Lident "unit"; _ }, []) -> Some Prim_unit
    | Ptyp_constr
        ( {
            txt =
              Longident.Ldot (Longident.Lident "JSON", "t")
              | Longident.Ldot (Longident.Ldot (Longident.Lident "Js", "Json"), "t");
            _;
          },
          [] ) ->
        Some Prim_json
    | _ -> None

let inline_encode_expr prim arg =
  match prim with
  | Prim_string -> Exp.construct lid_json_string (Some arg)
  | Prim_int -> Exp.construct lid_json_number (Some (apply1 exp_float_from_int arg))
  | Prim_float -> Exp.construct lid_json_number (Some arg)
  | Prim_bool -> Exp.construct lid_json_boolean (Some arg)
  | Prim_json -> arg
  | Prim_unit ->
      Exp.let_ Nonrecursive
        [ Vb.mk (Pat.construct lid_unit None) arg ]
        (Exp.construct lid_json_number (Some exp_zero_float))

let try_specialized_container { do_encode; do_decode } identifier type_args =
  let open Longident in
  match (identifier, type_args) with
  | Lident "array", [ elem_type ] -> (
      match classify_primitive elem_type with
      | Some Prim_string ->
          Some
            ( (if do_encode then Some exp_string_array_to_json else None),
              if do_decode then Some exp_string_array_from_json else None )
      | Some Prim_int ->
          Some
            ( (if do_encode then Some exp_int_array_to_json else None),
              if do_decode then Some exp_int_array_from_json else None )
      | Some Prim_float ->
          Some
            ( (if do_encode then Some exp_float_array_to_json else None),
              if do_decode then Some exp_float_array_from_json else None )
      | Some Prim_bool ->
          Some
            ( (if do_encode then Some exp_bool_array_to_json else None),
              if do_decode then Some exp_bool_array_from_json else None )
      | Some Prim_json ->
          Some
            ( (if do_encode then Some exp_json_array_to_json else None),
              if do_decode then
                Some
                  (Exp.apply ~attrs:[ attr_partial ] exp_array_from_json
                     [ (Nolabel, exp_json_from_json) ])
              else None )
      | _ -> None)
  | ( ( Lident "dict"
      | Ldot (Ldot (Lident "Js", "Dict"), "t")
      | Ldot (Lident "Dict", "t") ),
      [ elem_type ] ) -> (
      match classify_primitive elem_type with
      | Some Prim_string ->
          Some
            ( (if do_encode then Some exp_string_dict_to_json else None),
              if do_decode then Some exp_string_dict_from_json else None )
      | Some Prim_int ->
          Some
            ( (if do_encode then Some exp_int_dict_to_json else None),
              if do_decode then Some exp_int_dict_from_json else None )
      | Some Prim_float ->
          Some
            ( (if do_encode then Some exp_float_dict_to_json else None),
              if do_decode then Some exp_float_dict_from_json else None )
      | Some Prim_bool ->
          Some
            ( (if do_encode then Some exp_bool_dict_to_json else None),
              if do_decode then Some exp_bool_dict_from_json else None )
      | Some Prim_json ->
          Some
            ( (if do_encode then Some exp_json_dict_to_json else None),
              if do_decode then
                Some
                  (Exp.apply ~attrs:[ attr_partial ] exp_dict_from_json
                     [ (Nolabel, exp_json_from_json) ])
              else None )
      | _ -> None)
  | _ -> None

let rec parameterize_codecs type_args encoder_func decoder_func
    generator_settings =
  let sub_encoders, sub_decoders =
    type_args |> List.map (generate_codecs generator_settings) |> List.split
  in
  ( (match encoder_func with
    | None -> None
    | Some encoder_func ->
        sub_encoders
        |> List.map (fun e -> (Nolabel, Option.get e))
        |> Exp.apply ~attrs:[ attr_partial ] encoder_func
        |> Option.some),
    match decoder_func with
    | None -> None
    | Some decoder_func ->
        sub_decoders
        |> List.map (fun e -> (Nolabel, Option.get e))
        |> Exp.apply ~attrs:[ attr_partial ] decoder_func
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
  | Lident "bigint" ->
      ( (if do_encode then Some exp_bigint_to_json else None),
        if do_decode then Some exp_bigint_from_json else None )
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
  | Lident "result"
  | Ldot (Lident "Result", "t")
  | Ldot (Ldot (Lident "Belt", "Result"), "t") ->
      ( (if do_encode then Some exp_result_to_json else None),
        if do_decode then Some exp_result_from_json else None )
  | Lident "dict"
  | Ldot (Ldot (Lident "Js", "Dict"), "t")
  | Ldot (Lident "Dict", "t") ->
      ( (if do_encode then Some exp_dict_to_json else None),
        if do_decode then Some exp_dict_from_json else None )
  | Ldot (Ldot (Lident "Js", "Json"), "t") | Ldot (Lident "JSON", "t") ->
      ( (if do_encode then Some exp_json_to_json else None),
        if do_decode then Some exp_json_from_json else None )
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
      match custom_codec with
      | Error s -> fail ptyp_loc s
      | Ok None -> (
          match try_specialized_container generator_settings constr.txt type_args with
          | Some specialized -> specialized
          | None -> (
              let encode, decode =
                generate_constr_codecs generator_settings constr
              in
              match type_args with
              | [] -> (encode, decode)
              | _ ->
                  parameterize_codecs type_args encode decode generator_settings
              ))
      | Ok (Some attribute) -> (
          let expr = get_expression_from_payload attribute in
          let pat_e = Pat.var (mknoloc "e") in
          let pat_d = Pat.var (mknoloc "d") in
          let encode =
            if do_encode then
              Some
                (Exp.let_ Nonrecursive
                   [ Vb.mk (Pat.tuple [ pat_e; pat_any ]) expr ]
                   (Exp.ident (mknoloc (Longident.Lident "e"))))
            else None
          in
          let decode =
            if do_decode then
              Some
                (Exp.let_ Nonrecursive
                   [ Vb.mk (Pat.tuple [ pat_any; pat_d ]) expr ]
                   (Exp.ident (mknoloc (Longident.Lident "d"))))
            else None
          in
          match type_args with
          | [] -> (encode, decode)
          | _ -> parameterize_codecs type_args encode decode generator_settings))
  | _ -> fail ptyp_loc "This syntax is not yet handled by spice"
