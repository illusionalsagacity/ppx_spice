open Ast_406
open Asttypes
open Parsetree
open Ast_helper
open Utils

type parsed_decl = {
  name : string;
  key : expression;
  field : expression;
  codecs : expression option * expression option;
  default : expression option;
  is_optional : bool;
}

let exp_option_to_json = make_ident_expr "Spice.optionToJson"
let exp_option_from_json = make_ident_expr "Spice.optionFromJson"
let exp_dot = str_expr "."
let pat_dict = Pat.var (mknoloc "spice__dict")
let exp_dict = Exp.ident (mknoloc (Longident.Lident "spice__dict"))

let generate_encoder decls unboxed =
  if unboxed then
    let { codecs = e, _; field; _ } = List.hd decls in
    Utils.expr_func ~arity:1
      (Exp.fun_ Nolabel None pat_v (apply1 (Option.get e) field))
  else
    let arr_expr =
      decls
      |> List.map (fun { key; field; codecs = encoder, _; is_optional; _ } ->
             Exp.tuple
               [
                 key;
                 (if is_optional then exp_true else exp_false);
                 apply1_uapp (Option.get encoder) field;
               ])
      |> Exp.array
    in
    let body =
      Exp.constraint_
        (Exp.construct lid_js_json_object
           (Some
              (apply1_uapp exp_js_dict_from_array
                 (apply1_uapp exp_spice_filter_optional arr_expr))))
        ctyp_json_t
    in
    Utils.expr_func ~arity:1 (Exp.fun_ Nolabel None pat_v body)

let generate_dict_get { key; codecs = _, decoder; default; _ } =
  let decoder = Option.get decoder in
  match default with
  | Some default ->
      apply2_uapp exp_belt_option_get_with_default
        (apply2 exp_belt_option_map (apply2 exp_js_dict_get exp_dict key) decoder)
        (exp_ok default)
  | None ->
      apply1_uapp decoder
        (apply2_uapp exp_belt_option_get_with_default
           (apply2_uapp exp_js_dict_get exp_dict key)
           exp_js_json_null)

let generate_error_case { key; _ } =
  Exp.case pat_error_e
    (exp_error
       (Exp.record
          [ (lid_path, concat_expr exp_dot (concat_expr key exp_e_path)) ]
          (Some exp_e)))

let generate_final_record_expr decls =
  let fields =
    List.map
      (fun { name; is_optional; _ } ->
        let attrs = if is_optional then [ attr_optional ] else [] in
        (lid name, make_ident_expr ~attrs name))
      decls
  in
  exp_ok (Exp.record fields None)

let generate_success_case { name; _ } success_expr =
  Exp.case (pat_ok (Pat.var (mknoloc name))) success_expr

let rec generate_nested_switches_recurse all_decls remaining_decls =
  let current, success_expr =
    match remaining_decls with
    | [] -> fail Location.none "Spice internal error: [] not expected"
    | [ last ] -> (last, generate_final_record_expr all_decls)
    | first :: tail -> (first, generate_nested_switches_recurse all_decls tail)
  in
  Exp.match_ (generate_dict_get current)
    [ generate_success_case current success_expr; generate_error_case current ]

let generate_nested_switches decls =
  generate_nested_switches_recurse decls decls

let generate_decoder decls unboxed =
  if unboxed then
    let { codecs = _, d; name; _ } = List.hd decls in
    let record_expr = Exp.record [ (lid name, exp_v) ] None in
    let body =
      apply2 exp_belt_result_map
        (apply1 (Option.get d) exp_v)
        (Exp.fun_ Nolabel None pat_v record_expr)
    in
    Utils.expr_func ~arity:1 (Exp.fun_ Nolabel None pat_v body)
  else
    let body =
      Exp.match_
        (Exp.constraint_ exp_v ctyp_json_t)
        [
          Exp.case
            (Pat.construct lid_js_json_object (Some pat_dict))
            (generate_nested_switches decls);
          Exp.case pat_any (spice_error_expr (str_expr "Not an object") exp_v);
        ]
    in
    Utils.expr_func ~arity:1 (Exp.fun_ Nolabel None pat_v body)

let parse_decl generator_settings
    { pld_name = { txt; _ }; pld_loc; pld_type; pld_attributes; _ } =
  let default =
    match get_attribute_by_name pld_attributes "spice.default" with
    | Ok (Some attribute) -> Some (get_expression_from_payload attribute)
    | Ok None -> None
    | Error s -> fail pld_loc s
  in
  let key =
    match get_attribute_by_name pld_attributes "spice.key" with
    | Ok (Some attribute) -> get_expression_from_payload attribute
    | Ok None -> str_expr txt
    | Error s -> fail pld_loc s
  in
  let is_optional =
    match get_attribute_by_name pld_attributes "res.optional" with
    | Ok (Some _) -> true
    | _ -> (
        match get_attribute_by_name pld_attributes "ns.optional" with
        | Ok (Some _) -> true
        | _ -> false)
  in
  let codecs = Codecs.generate_codecs generator_settings pld_type in
  let codecs =
    if is_optional then
      match codecs with
      | Some encode, Some decode ->
          ( Some
              (Exp.apply ~attrs:attrs_partial_uapp exp_option_to_json
                 [ (Nolabel, encode) ]),
            Some
              (Exp.apply ~attrs:attrs_partial_uapp exp_option_from_json
                 [ (Nolabel, decode) ]) )
      | Some encode, None ->
          ( Some
              (Exp.apply ~attrs:attrs_partial_uapp exp_option_to_json
                 [ (Nolabel, encode) ]),
            None )
      | None, Some decode ->
          ( None,
            Some
              (Exp.apply ~attrs:attrs_partial_uapp exp_option_from_json
                 [ (Nolabel, decode) ]) )
      | None, None -> codecs
    else codecs
  in
  {
    name = txt;
    key;
    field = Exp.field exp_v (lid txt);
    codecs;
    default;
    is_optional;
  }

let generate_codecs ({ do_encode; do_decode } as generator_settings) decls
    unboxed =
  let parsed_decls = List.map (parse_decl generator_settings) decls in
  ( (if do_encode then Some (generate_encoder parsed_decls unboxed) else None),
    if do_decode then Some (generate_decoder parsed_decls unboxed) else None )
