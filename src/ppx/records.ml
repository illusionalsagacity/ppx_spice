open Ast_406
open Asttypes
open Parsetree
open Ast_helper
open Utils

type option_kind =
  | Required
  | Optional_unwrapped
      (* Either field?: t (unwrapped inner type is t) or field: option<t>
         without an outer @spice.codec (unwrapped inner type is t). *)
  | Optional_custom_codec
      (* field: option<t> with an outer @spice.codec on option<t> itself. *)

type parsed_decl = {
  name : string;
  key : expression;
  field : expression;
  codecs : expression option * expression option;
  prim : Codecs.primitive_kind option;
  default : expression option;
  is_optional : bool;
  option_kind : option_kind;
}

(* The decoder binds every field under its own name, so the generated code's
   own binders carry a prefix: a field called [f], [raw], [v], ... must not
   shadow them (or be shadowed by them before the record is built), and they
   must not capture identifiers in @spice.key / @spice.default / @spice.codec
   payloads. *)
let tmp_name name = "spice__" ^ name
let tmp_exp name = Exp.ident (mknoloc (Longident.Lident (tmp_name name)))
let tmp_pat name = Pat.var (mknoloc (tmp_name name))
let exp_json = tmp_exp "json"
let pat_json = tmp_pat "json"
let exp_dict = tmp_exp "dict"
let pat_dict = tmp_pat "dict"
let exp_x = tmp_exp "x"
let pat_x = tmp_pat "x"
let exp_f = tmp_exp "f"
let pat_f = tmp_pat "f"
let exp_opt = tmp_exp "opt"
let pat_opt = tmp_pat "opt"
let exp_raw = tmp_exp "raw"
let pat_raw = tmp_pat "raw"
let raw_alias = mknoloc (tmp_name "raw")
let pat_err_alias =
  Pat.mk (Ppat_alias (Pat.construct lid_error (Some pat_any), mknoloc "err"))
let exp_err = Exp.ident (mknoloc (Longident.Lident "err"))
let exp_option_from_json = make_ident_expr "Spice.optionFromJson"

(* Pre-allocated JSON variant patterns for zero-allocation optional primitive checks *)
let pat_json_string_any = Pat.construct lid_json_string (Some pat_any)
let pat_json_number_any = Pat.construct lid_json_number (Some pat_any)
let pat_json_bool_any = Pat.construct lid_json_boolean (Some pat_any)
let pat_json_array_any = Pat.construct lid_json_array (Some pat_any)
let pat_json_object_any = Pat.construct lid_json_object (Some pat_any)

let pat_or_list = function
  | [] -> pat_any
  | p :: ps -> List.fold_left (fun acc q -> Pat.mk (Ppat_or (acc, q))) p ps

let pat_not_string_raw =
  Pat.mk
    (Ppat_alias
       ( pat_or_list
           [
             pat_json_number_any;
             pat_json_bool_any;
             pat_json_array_any;
             pat_json_object_any;
           ],
         raw_alias ))

let pat_not_number_raw =
  Pat.mk
    (Ppat_alias
       ( pat_or_list
           [
             pat_json_string_any;
             pat_json_bool_any;
             pat_json_array_any;
             pat_json_object_any;
           ],
         raw_alias ))

let pat_not_bool_raw =
  Pat.mk
    (Ppat_alias
       ( pat_or_list
           [
             pat_json_string_any;
             pat_json_number_any;
             pat_json_array_any;
             pat_json_object_any;
           ],
         raw_alias ))

let pat_number_f_as_raw =
  Pat.mk (Ppat_alias (Pat.construct lid_json_number (Some pat_f), raw_alias))

let encode_value prim encoder arg =
  match prim with
  | Some p -> Codecs.inline_encode_expr p arg
  | None -> apply1 (Option.get encoder) arg

let generate_encoder decls unboxed =
  match unboxed with
  | true ->
      let { codecs = e, _; prim; field; _ } = List.hd decls in
      Utils.expr_func ~arity:1
        (Exp.fun_ Nolabel None pat_v (encode_value prim e field))
  | false ->
      let ret_expr =
        Exp.constraint_
          (Exp.construct lid_json_object (Some exp_dict))
          ctyp_json_t
      in
      let stmts =
        List.fold_right
          (fun { key; field; codecs = encoder, _; prim; option_kind; _ } acc ->
            let stmt =
              match option_kind with
              | Required ->
                  apply3 exp_dict_set exp_dict key
                    (encode_value prim encoder field)
              | Optional_unwrapped ->
                  Exp.match_ field
                    [
                      Exp.case pat_none exp_unit;
                      Exp.case (pat_some pat_x)
                        (apply3 exp_dict_set exp_dict key
                           (encode_value prim encoder exp_x));
                    ]
              | Optional_custom_codec ->
                  Exp.match_ (apply1 (Option.get encoder) field)
                    [
                      Exp.case pat_none exp_unit;
                      Exp.case (pat_some pat_x)
                        (apply3 exp_dict_set exp_dict key exp_x);
                    ]
            in
            Exp.sequence stmt acc)
          decls ret_expr
      in
      let body =
        Exp.let_ Nonrecursive
          [ Vb.mk pat_dict (apply1 exp_dict_make exp_unit) ]
          stmts
      in
      Utils.expr_func ~arity:1 (Exp.fun_ Nolabel None pat_v body)

(* O(n) sequential nested decoder with direct Dict.get matching and
   zero-allocation inlined primitive decoding *)
let generate_nested_decoder decls =
  let ok_expr =
    let record_fields =
      List.map
        (fun { name; is_optional; _ } ->
          let attrs = if is_optional then [ Utils.attr_optional ] else [] in
          (lid name, make_ident_expr ~attrs name))
        decls
    in
    exp_ok (Exp.record record_fields None)
  in
  let field_path_expr key =
    match key with
    | { pexp_desc = Pexp_constant (Pconst_string (s, delim)); _ } ->
        str_expr ?delim ("." ^ s)
    | _ -> concat_expr (str_expr ".") key
  in
  let error_path_expr key =
    match key with
    | { pexp_desc = Pexp_constant (Pconst_string (s, delim)); _ } ->
        concat_expr (str_expr ?delim ("." ^ s)) exp_e_path
    | _ -> concat_expr (str_expr ".") (concat_expr key exp_e_path)
  in
  let missing_error_expr key =
    match key with
    | { pexp_desc = Pexp_constant (Pconst_string (s, delim)); _ } ->
        spice_error_expr
          ~path:(str_expr ?delim ("." ^ s))
          (str_expr ?delim (s ^ " missing"))
          exp_json
    | _ ->
        spice_error_expr
          ~path:(concat_expr (str_expr ".") key)
          (concat_expr key (str_expr " missing"))
          exp_json
  in
  let build_optional_prim_step ~get_expr ~key ~var_pat ~default ~wrong_pat
      ~wrong_msg ~ctor_lid ~extract_val acc =
    let err_path = field_path_expr key in
    let extract_cases =
      let some_case =
        Exp.case (pat_some (Pat.construct ctor_lid (Some pat_x))) extract_val
      in
      match default with
      | None -> [ some_case; Exp.case pat_any exp_none ]
      | Some def ->
          [ some_case; Exp.case pat_none def; Exp.case pat_any exp_none ]
    in
    let ok_branch =
      Exp.let_ Nonrecursive
        [ Vb.mk var_pat (Exp.match_ exp_opt extract_cases) ]
        acc
    in
    Exp.match_ get_expr
      [
        Exp.case (pat_some wrong_pat)
          (spice_error_expr ~path:err_path (str_expr wrong_msg) exp_raw);
        Exp.case pat_opt ok_branch;
      ]
  in
  let build_field_step d acc =
    let { name; key; codecs = _, decoder; prim; default; option_kind; _ } = d in
    let var_pat = Pat.var (mknoloc name) in
    let err_path = field_path_expr key in
    let get_expr = apply2 exp_dict_get exp_dict key in
    match (option_kind, prim, default) with
    (* Fast path 1: Required primitive without default (0 Ok boxes, 0 calls) *)
    | Required, Some Codecs.Prim_string, None ->
        Exp.match_ get_expr
          [
            Exp.case pat_none (missing_error_expr key);
            Exp.case (pat_some (Pat.construct lid_json_string (Some var_pat))) acc;
            Exp.case (pat_some pat_raw)
              (spice_error_expr ~path:err_path (str_expr "Not a string") exp_raw);
          ]
    | Required, Some Codecs.Prim_float, None ->
        Exp.match_ get_expr
          [
            Exp.case pat_none (missing_error_expr key);
            Exp.case (pat_some (Pat.construct lid_json_number (Some var_pat))) acc;
            Exp.case (pat_some pat_raw)
              (spice_error_expr ~path:err_path (str_expr "Not a number") exp_raw);
          ]
    | Required, Some Codecs.Prim_bool, None ->
        Exp.match_ get_expr
          [
            Exp.case pat_none (missing_error_expr key);
            Exp.case (pat_some (Pat.construct lid_json_boolean (Some var_pat))) acc;
            Exp.case (pat_some pat_raw)
              (spice_error_expr ~path:err_path (str_expr "Not a boolean") exp_raw);
          ]
    | Required, Some Codecs.Prim_int, None ->
        let name_exp = make_ident_expr name in
        let int_check =
          Exp.let_ Nonrecursive
            [ Vb.mk var_pat (apply1 exp_int_from_float exp_f) ]
            (Exp.ifthenelse
               (apply2 exp_eq (apply1 exp_float_from_int name_exp) exp_f)
               acc
               (Some
                  (spice_error_expr ~path:err_path (str_expr "Not an integer")
                     (Exp.construct lid_json_number (Some exp_f)))))
        in
        Exp.match_ get_expr
          [
            Exp.case pat_none (missing_error_expr key);
            Exp.case (pat_some (Pat.construct lid_json_number (Some pat_f)))
              int_check;
            Exp.case (pat_some pat_raw)
              (spice_error_expr ~path:err_path (str_expr "Not a number") exp_raw);
          ]
    | Required, Some Codecs.Prim_json, None ->
        Exp.match_ get_expr
          [
            Exp.case pat_none (missing_error_expr key);
            Exp.case (pat_some var_pat) acc;
          ]
    (* Fast path 2: Optional primitive (0 Ok boxes, 0 closures, 0 calls) *)
    | Optional_unwrapped, Some Codecs.Prim_string, default ->
        build_optional_prim_step ~get_expr ~key ~var_pat ~default
          ~wrong_pat:pat_not_string_raw ~wrong_msg:"Not a string"
          ~ctor_lid:lid_json_string ~extract_val:(exp_some exp_x) acc
    | Optional_unwrapped, Some Codecs.Prim_float, default ->
        build_optional_prim_step ~get_expr ~key ~var_pat ~default
          ~wrong_pat:pat_not_number_raw ~wrong_msg:"Not a number"
          ~ctor_lid:lid_json_number ~extract_val:(exp_some exp_x) acc
    | Optional_unwrapped, Some Codecs.Prim_bool, default ->
        build_optional_prim_step ~get_expr ~key ~var_pat ~default
          ~wrong_pat:pat_not_bool_raw ~wrong_msg:"Not a boolean"
          ~ctor_lid:lid_json_boolean ~extract_val:(exp_some exp_x) acc
    | Optional_unwrapped, Some Codecs.Prim_int, default ->
        let not_int_guard =
          apply2 exp_neq
            (apply1 exp_float_from_int (apply1 exp_int_from_float exp_f))
            exp_f
        in
        let extract_cases =
          let some_case =
            Exp.case
              (pat_some (Pat.construct lid_json_number (Some pat_f)))
              (exp_some (apply1 exp_int_from_float exp_f))
          in
          match default with
          | None -> [ some_case; Exp.case pat_any exp_none ]
          | Some def ->
              [ some_case; Exp.case pat_none def; Exp.case pat_any exp_none ]
        in
        let ok_branch =
          Exp.let_ Nonrecursive
            [ Vb.mk var_pat (Exp.match_ exp_opt extract_cases) ]
            acc
        in
        Exp.match_ get_expr
          [
            Exp.case (pat_some pat_not_number_raw)
              (spice_error_expr ~path:err_path (str_expr "Not a number") exp_raw);
            Exp.case ~guard:not_int_guard (pat_some pat_number_f_as_raw)
              (spice_error_expr ~path:err_path (str_expr "Not an integer")
                 exp_raw);
            Exp.case pat_opt ok_branch;
          ]
    | Optional_unwrapped, Some Codecs.Prim_json, default ->
        let none_val = match default with Some def -> def | None -> exp_none in
        Exp.let_ Nonrecursive
          [
            Vb.mk var_pat
              (Exp.match_ get_expr
                 [
                   Exp.case pat_none none_val;
                   Exp.case (pat_some pat_json_null) exp_none;
                   Exp.case (pat_some pat_x) (exp_some exp_x);
                 ]);
          ]
          acc
    (* Generic fallback for non-primitive / custom-codec / defaulted required fields *)
    | _ -> (
        let err_case =
          Exp.case pat_error_e
            (spice_error_expr ~path:(error_path_expr key) exp_e_message
               exp_e_value)
        in
        let ok_case = Exp.case (pat_ok var_pat) acc in
        match decoder with
        | None -> missing_error_expr key
        | Some decode -> (
            match (option_kind, default) with
            | Required, None ->
                Exp.match_ get_expr
                  [
                    Exp.case pat_none (missing_error_expr key);
                    Exp.case (pat_some pat_raw)
                      (Exp.match_ (apply1 decode exp_raw) [ err_case; ok_case ]);
                  ]
            | Required, Some def ->
                let field_res =
                  Exp.match_ get_expr
                    [
                      Exp.case pat_none (exp_ok def);
                      Exp.case (pat_some pat_raw) (apply1 decode exp_raw);
                    ]
                in
                Exp.match_ field_res [ err_case; ok_case ]
            | Optional_unwrapped, _ ->
                let none_val =
                  match default with Some def -> def | None -> exp_none
                in
                let field_res =
                  Exp.match_ get_expr
                    [
                      Exp.case pat_none (exp_ok none_val);
                      Exp.case (pat_some pat_raw)
                        (apply2 exp_option_from_json decode exp_raw);
                    ]
                in
                Exp.match_ field_res [ err_case; ok_case ]
            | Optional_custom_codec, _ ->
                let none_val =
                  match default with Some def -> def | None -> exp_none
                in
                let field_res =
                  Exp.match_ get_expr
                    [
                      Exp.case pat_none (exp_ok none_val);
                      Exp.case (pat_some pat_raw) (apply1 decode exp_raw);
                    ]
                in
                Exp.match_ field_res [ err_case; ok_case ]))
  in
  List.fold_right build_field_step decls ok_expr

let generate_decoder decls unboxed =
  match unboxed with
  | true ->
      let { codecs = _, d; name; _ } = List.hd decls in
      let record_expr = Exp.record [ (lid name, exp_v) ] None in
      let body =
        Exp.match_
          (apply1 (Option.get d) exp_v)
          [
            Exp.case (pat_ok pat_v) (exp_ok record_expr);
            Exp.case pat_err_alias exp_err;
          ]
      in
      Utils.expr_func ~arity:1 (Exp.fun_ Nolabel None pat_v body)
  | false ->
      let body =
        Exp.match_
          (Exp.constraint_ exp_json ctyp_json_t)
          [
            Exp.case
              (Pat.construct lid_json_object (Some pat_dict))
              (generate_nested_decoder decls);
            Exp.case pat_any
              (spice_error_expr (str_expr "Not an object") exp_json);
          ]
      in
      Utils.expr_func ~arity:1 (Exp.fun_ Nolabel None pat_json body)

let has_optional_attr attrs =
  let rec loop = function
    | [] -> false
    | ({ Location.txt = "ns.optional" | "res.optional"; _ }, _) :: _ -> true
    | _ :: rest -> loop rest
  in
  loop attrs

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
    | Ok None -> str_expr ~delim:"*j" txt
    | Error s -> fail pld_loc s
  in
  let is_optional = has_optional_attr pld_attributes in
  let option_kind, codec_type =
    if is_optional then (Optional_unwrapped, pld_type)
    else
      match pld_type.ptyp_desc with
      | Ptyp_constr ({ txt = Longident.Lident "option"; _ }, [ inner_type ]) ->
          if has_spice_codec pld_type.ptyp_attributes then
            (Optional_custom_codec, pld_type)
          else (Optional_unwrapped, inner_type)
      | _ -> (Required, pld_type)
  in
  let prim =
    match option_kind with
    | Optional_custom_codec -> None
    | Required | Optional_unwrapped -> Codecs.classify_primitive codec_type
  in
  let codecs = Codecs.generate_codecs generator_settings codec_type in
  {
    name = txt;
    key;
    field = Exp.field exp_v (lid txt);
    codecs;
    prim;
    default;
    is_optional;
    option_kind;
  }

let generate_codecs ({ do_encode; do_decode } as generator_settings) decls
    unboxed =
  let parsed_decls = List.map (parse_decl generator_settings) decls in
  ( (if do_encode then Some (generate_encoder parsed_decls unboxed) else None),
    if do_decode then Some (generate_decoder parsed_decls unboxed) else None )
