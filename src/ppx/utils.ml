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
let lid_some = mknoloc (Longident.Lident "Some")
let lid_none = mknoloc (Longident.Lident "None")
let lid_unit = mknoloc (Longident.Lident "()")
let lid_json_string = lid "JSON.String"
let lid_json_number = lid "JSON.Number"
let lid_json_boolean = lid "JSON.Boolean"
let lid_json_array = lid "JSON.Array"
let lid_json_object = lid "JSON.Object"
let lid_json_null = lid "JSON.Null"
let lid_float_from_int = lid "Float.fromInt"
let lid_int_from_float = lid "Int.fromFloat"
let lid_spice_error = lid "Spice.error"
let lid_spice_decode_error = lid "Spice.decodeError"
let lid_dict_make = lid "Dict.make"
let lid_dict_get = lid "Dict.get"
let lid_dict_set = lid "Dict.set"
let lid_array_length = lid "Array.length"
let lid_array_get_unsafe = lid "Array.getUnsafe"
let lid_concat = mknoloc (Longident.Lident "^")
let lid_neq = mknoloc (Longident.Lident "<>")
let lid_phys_neq = mknoloc (Longident.Lident "!=")
let lid_path = mknoloc (Longident.Lident "path")
let lid_message = mknoloc (Longident.Lident "message")
let lid_value = mknoloc (Longident.Lident "value")
let exp_unit = Exp.construct lid_unit None
let exp_none = Exp.construct lid_none None
let exp_spice_error = Exp.ident lid_spice_error
let exp_dict_make = Exp.ident lid_dict_make
let exp_dict_get = Exp.ident lid_dict_get
let exp_dict_set = Exp.ident lid_dict_set
let exp_array_length = Exp.ident lid_array_length
let exp_array_get_unsafe = Exp.ident lid_array_get_unsafe
let exp_concat = Exp.ident lid_concat
let exp_eq = Exp.ident (mknoloc (Longident.Lident "="))
let exp_neq = Exp.ident lid_neq
let exp_phys_neq = Exp.ident lid_phys_neq
let exp_float_from_int = Exp.ident lid_float_from_int
let exp_int_from_float = Exp.ident lid_int_from_float
let pat_any = Pat.any ()
let pat_none = Pat.construct lid_none None
let pat_json_null = Pat.construct lid_json_null None
let pat_v = Pat.var (mknoloc "v")
let exp_v = Exp.ident (mknoloc (Longident.Lident "v"))
let ctyp_json_t = Typ.constr (lid "JSON.t") []
let ctyp_decode_error = Typ.constr lid_spice_decode_error []

let pat_error_e =
  Pat.construct lid_error
    (Some (Pat.constraint_ (Pat.var (mknoloc "e")) ctyp_decode_error))

let exp_e = Exp.ident (mknoloc (Longident.Lident "e"))
let exp_e_path = Exp.field exp_e lid_path
let exp_e_message = Exp.field exp_e lid_message
let exp_e_value = Exp.field exp_e lid_value
let exp_ok e = Exp.construct lid_ok (Some e)
let exp_some e = Exp.construct lid_some (Some e)
let exp_error e = Exp.construct lid_error (Some e)
let pat_ok p = Pat.construct lid_ok (Some p)
let pat_some p = Pat.construct lid_some (Some p)
let str_expr ?delim s = Exp.constant (Pconst_string (s, delim))
let int_expr i = Exp.constant (Const.int i)
let apply1 fn a = Exp.apply fn [ (Nolabel, a) ]
let apply2 fn a b = Exp.apply fn [ (Nolabel, a); (Nolabel, b) ]
let apply3 fn a b c = Exp.apply fn [ (Nolabel, a); (Nolabel, b); (Nolabel, c) ]
let concat_expr a b = apply2 exp_concat a b

let spice_error_expr ?path msg v =
  match path with
  | None -> apply2 exp_spice_error msg v
  | Some p ->
      Exp.apply exp_spice_error
        [ (Labelled "path", p); (Nolabel, msg); (Nolabel, v) ]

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

let check_duplicate_as_aliases aliases =
  let seen_strings = Hashtbl.create 8 in
  let seen_floats = Hashtbl.create 8 in
  List.iter
    (fun { pexp_desc; pexp_loc; _ } ->
      match pexp_desc with
      | Pexp_constant (Pconst_string (s, _)) ->
          if Hashtbl.mem seen_strings s then
            fail pexp_loc (Printf.sprintf "Duplicate @spice.as value %S" s)
          else Hashtbl.add seen_strings s ()
      | Pexp_constant (Pconst_float (raw, _)) -> (
          match float_of_string_opt raw with
          | Some f ->
              if Hashtbl.mem seen_floats f then
                fail pexp_loc (Printf.sprintf "Duplicate @spice.as value %s" raw)
              else Hashtbl.add seen_floats f ()
          | None -> ())
      | _ -> ())
    aliases

let index_const i = str_expr ~delim:"*j" ("[" ^ string_of_int i ^ "]")

let attr_optional : attribute = (mknoloc "res.optional", PStr [])
let attr_partial : attribute = (mknoloc "res.partial", PStr [])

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

let check_option_type { ptyp_desc; _ } =
  match ptyp_desc with
  | Ptyp_constr ({ txt = Longident.Lident "option"; _ }, [ _ ]) -> true
  | _ -> false

(* A duplicated @spice.codec counts as present so callers fall through to
   Codecs.generate_codecs, which reports the duplicate with its location. *)
let has_spice_codec attrs =
  match get_attribute_by_name attrs "spice.codec" with
  | Ok (Some _) | Error _ -> true
  | Ok None -> false
