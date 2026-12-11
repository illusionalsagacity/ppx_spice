open Ast_406
open Asttypes
open Parsetree
open Ast_helper

exception Spice_error of Location.t * string

let annotation_name = "spice"
let encoder_func_suffix = "_encode"
let decoder_func_suffix = "_decode"
let encoder_var_prefix = "encoder_"
let decoder_var_prefix = "decoder_"
let fail loc message = raise (Spice_error (loc, message))
let mkloc = Location.mkloc
let mknoloc = Location.mknoloc
let lid ?(loc = Location.none) s = mkloc (Longident.parse s) loc
let make_ident_expr ?attrs s = Exp.ident ?attrs (mknoloc (Longident.parse s))

(* Pre-allocated common AST nodes to avoid repeated allocation per field/constructor *)
let lid_ok = mknoloc (Longident.Lident "Ok")
let lid_error = mknoloc (Longident.Lident "Error")
let lid_true = mknoloc (Longident.Lident "true")
let lid_false = mknoloc (Longident.Lident "false")
let lid_js_json_string = lid "Js.Json.String"
let lid_js_json_number = lid "Js.Json.Number"
let lid_js_json_array = lid "Js.Json.Array"
let lid_js_json_object = lid "Js.Json.Object"
let lid_js_json_jsonstring = lid "Js.Json.JSONString"
let lid_js_json_jsonnumber = lid "Js.Json.JSONNumber"
let lid_js_json_jsonarray = lid "Js.Json.JSONArray"
let lid_spice_error = lid "Spice.error"
let lid_spice_decode_error = lid "Spice.decodeError"
let lid_spice_filter_optional = lid "Spice.filterOptional"
let lid_js_json_null = lid "Js.Json.null"
let lid_js_json_array_fn = lid "Js.Json.array"
let lid_js_json_classify = lid "Js.Json.classify"
let lid_js_dict_from_array = lid "Js.Dict.fromArray"
let lid_js_dict_get = lid "Js.Dict.get"
let lid_js_array_length = lid "Js.Array.length"
let lid_js_array_map = lid "Js.Array.map"
let lid_belt_option_get_with_default = lid "Belt.Option.getWithDefault"
let lid_belt_option_map = lid "Belt.Option.map"
let lid_belt_array_get_exn = lid "Belt.Array.getExn"
let lid_belt_result_map = lid "Belt.Result.map"
let lid_concat = mknoloc (Longident.Lident "^")
let lid_eq = mknoloc (Longident.Lident "=")
let lid_neq = mknoloc (Longident.Lident "<>")
let lid_phys_neq = mknoloc (Longident.Lident "!=")
let lid_path = mknoloc (Longident.Lident "path")
let exp_true = Exp.construct lid_true None
let exp_false = Exp.construct lid_false None
let exp_spice_error = Exp.ident lid_spice_error
let exp_spice_filter_optional = Exp.ident lid_spice_filter_optional
let exp_js_json_null = Exp.ident lid_js_json_null
let exp_js_json_array_fn = Exp.ident lid_js_json_array_fn
let exp_js_json_classify = Exp.ident lid_js_json_classify
let exp_js_dict_from_array = Exp.ident lid_js_dict_from_array
let exp_js_dict_get = Exp.ident lid_js_dict_get
let exp_js_array_length = Exp.ident lid_js_array_length
let exp_js_array_map = Exp.ident lid_js_array_map
let exp_belt_option_get_with_default = Exp.ident lid_belt_option_get_with_default
let exp_belt_option_map = Exp.ident lid_belt_option_map
let exp_belt_array_get_exn = Exp.ident lid_belt_array_get_exn
let exp_belt_result_map = Exp.ident lid_belt_result_map
let exp_concat = Exp.ident lid_concat
let exp_eq = Exp.ident lid_eq
let exp_neq = Exp.ident lid_neq
let exp_phys_neq = Exp.ident lid_phys_neq
let pat_any = Pat.any ()
let pat_v = Pat.var (mknoloc "v")
let exp_v = Exp.ident (mknoloc (Longident.Lident "v"))
let ctyp_json_t = Typ.constr (lid "Js.Json.t") []
let ctyp_decode_error = Typ.constr lid_spice_decode_error []

let pat_error_e =
  Pat.construct lid_error
    (Some (Pat.constraint_ (Pat.var (mknoloc "e")) ctyp_decode_error))

let exp_e = Exp.ident (mknoloc (Longident.Lident "e"))
let exp_e_path = Exp.field exp_e lid_path
let exp_ok e = Exp.construct lid_ok (Some e)
let exp_error e = Exp.construct lid_error (Some e)
let pat_ok p = Pat.construct lid_ok (Some p)
let str_expr ?delim s = Exp.constant (Pconst_string (s, delim))
let int_expr i = Exp.constant (Const.int i)
let attr_optional : attribute = (mknoloc "res.optional", PStr [])
let attr_partial : attribute = (mknoloc "res.partial", PStr [])
let attr_uapp : attribute = (mknoloc "res.uapp", PStr [])
let attrs_uapp = [ attr_uapp ]
let attrs_partial_uapp = [ attr_partial; attr_uapp ]
let apply1 fn a = Exp.apply fn [ (Nolabel, a) ]
let apply2 fn a b = Exp.apply fn [ (Nolabel, a); (Nolabel, b) ]
let apply1_uapp fn a = Exp.apply ~attrs:attrs_uapp fn [ (Nolabel, a) ]
let apply2_uapp fn a b = Exp.apply ~attrs:attrs_uapp fn [ (Nolabel, a); (Nolabel, b) ]
let concat_expr a b = apply2 exp_concat a b
let spice_error_expr msg v = apply2_uapp exp_spice_error msg v
let spice_error_expr_plain msg v = apply2 exp_spice_error msg v

let tuple_or_singleton tuple = function
  | [ x ] -> x
  | l -> tuple l

let get_attribute_by_name attributes name =
  let rec loop found = function
    | [] -> Ok found
    | (({ Location.txt; _ }, _) as attr) :: rest ->
        if txt = name then
          match found with
          | None -> loop (Some attr) rest
          | Some _ -> Error ("Too many occurrences of \"" ^ name ^ "\" attribute")
        else loop found rest
  in
  loop None attributes

type generator_settings = { do_encode : bool; do_decode : bool }

let encode_only = { do_encode = true; do_decode = false }
let decode_only = { do_encode = false; do_decode = true }

let get_generator_settings_from_attributes attributes =
  match get_attribute_by_name attributes annotation_name with
  | Ok (Some _) -> Ok (Some { do_encode = true; do_decode = true })
  | Error _ as e -> e
  | Ok None -> (
      match
        ( get_attribute_by_name attributes "spice.decode",
          get_attribute_by_name attributes "spice.encode" )
      with
      | Ok (Some _), Ok (Some _) ->
          Ok (Some { do_encode = true; do_decode = true })
      | Ok (Some _), Ok None -> Ok (Some decode_only)
      | Ok None, Ok (Some _) -> Ok (Some encode_only)
      | Ok None, Ok None -> Ok None
      | (Error _ as e), _ -> e
      | _, (Error _ as e) -> e)

let get_expression_from_payload ({ Location.loc; _ }, payload) =
  match payload with
  | PStr [ { pstr_desc = Pstr_eval (expr, _); _ } ] -> expr
  | _ -> fail loc "Expected expression as attribute payload"

let get_param_names params =
  List.map
    (fun ({ ptyp_desc; ptyp_loc; _ }, _) ->
      match ptyp_desc with
      | Ptyp_var s -> s
      | _ -> fail ptyp_loc "Unhandled param type")
    params

let get_string_from_expression { pexp_desc; pexp_loc; _ } =
  match pexp_desc with
  | Pexp_constant (Pconst_string _ as const) -> Some const
  | Pexp_constant (Pconst_float _) -> None
  | _ -> fail pexp_loc "cannot find a name??"

let get_float_from_expression { pexp_desc; pexp_loc; _ } =
  match pexp_desc with
  | Pexp_constant (Pconst_string _) -> None
  | Pexp_constant (Pconst_float _ as const) -> Some const
  | _ -> fail pexp_loc "cannot find a name??"

let index_const i = str_expr ("[" ^ string_of_int i ^ "]")

let lid_function_dollar = mknoloc (Longident.Lident "Function$")
let lid_function_dollar_typ = mknoloc (Longident.Lident "function$")

let attr_arity_1 : attribute =
  Attr.mk (mknoloc "res.arity") (PStr [ Str.eval (Exp.constant (Const.int 1)) ])

let expr_func ?(loc = Location.none) ~arity e =
  let attr_arity =
    if arity = 1 && loc == Location.none then attr_arity_1
    else
      Attr.mk { txt = "res.arity"; loc }
        (PStr [ Str.eval (Exp.constant (Const.int arity)) ])
  in
  let fn_lid =
    if loc == Location.none then lid_function_dollar
    else { txt = Longident.Lident "Function$"; loc }
  in
  Exp.construct ~attrs:[ attr_arity ] fn_lid (Some e)

let ctyp_arrow ?(loc = Location.none) ~arity ctyp =
  let arity = "Has_arity" ^ string_of_int arity in
  Typ.constr ~loc lid_function_dollar_typ
    [ ctyp; Typ.variant [ Rf.tag (mknoloc arity) true [] ] Closed None ]
