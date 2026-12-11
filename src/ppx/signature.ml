open Ast_406
open Asttypes
open Parsetree
open Ast_helper
open Utils

let lid_result = mknoloc (Longident.Lident "result")

let make_result_type value_type =
  Typ.constr lid_result [ value_type; ctyp_decode_error ]

(** For parameterized types, generate a function type that takes all type
    parameter codecs at once and returns the final encoder.

    e.g., for [type t<'a, 'b>], generates:
    [('a => Js.Json.t, 'b => Js.Json.t) => t<'a, 'b> => Js.Json.t] *)
let add_encoder_params param_names result_type =
  match param_names with
  | [] -> result_type
  | _ ->
      let num_params, params_arrow =
        List.fold_right
          (fun name (count, acc) ->
            let param_type =
              Typ.arrow Nolabel (Typ.var name) ctyp_json_t
              |> Utils.ctyp_arrow ~arity:1
            in
            (count + 1, Typ.arrow Nolabel param_type acc))
          param_names (0, result_type)
      in
      Utils.ctyp_arrow ~arity:num_params params_arrow

(** For parameterized types, generate a function type that takes all type
    parameter codecs at once and returns the final decoder.

    e.g., for [type t<'a, 'b>], generates:
    [(Js.Json.t => result<'a, _>, Js.Json.t => result<'b, _>) =>
     Js.Json.t => result<t<'a, 'b>, _>] *)
let add_decoder_params param_names result_type =
  match param_names with
  | [] -> result_type
  | _ ->
      let num_params, params_arrow =
        List.fold_right
          (fun name (count, acc) ->
            let param_type =
              Typ.arrow Nolabel ctyp_json_t (make_result_type (Typ.var name))
              |> Utils.ctyp_arrow ~arity:1
            in
            (count + 1, Typ.arrow Nolabel param_type acc))
          param_names (0, result_type)
      in
      Utils.ctyp_arrow ~arity:num_params params_arrow

let generate_sig_decls { do_encode; do_decode } type_name param_names =
  let value_type =
    param_names |> List.map Typ.var |> Typ.constr (lid type_name)
  in
  let decls =
    if do_decode then
      let decoder_name = type_name ^ decoder_func_suffix in
      let typ =
        Typ.arrow Nolabel ctyp_json_t (make_result_type value_type)
        |> Utils.ctyp_arrow ~arity:1
        |> add_decoder_params param_names
      in
      [ Sig.value (Val.mk (mknoloc decoder_name) typ) ]
    else []
  in
  if do_encode then
    let encoder_name = type_name ^ encoder_func_suffix in
    let typ =
      Typ.arrow Nolabel value_type ctyp_json_t
      |> Utils.ctyp_arrow ~arity:1
      |> add_encoder_params param_names
    in
    Sig.value (Val.mk (mknoloc encoder_name) typ) :: decls
  else decls

let map_type_decl
    { ptype_attributes; ptype_name = { txt = type_name; _ }; ptype_params; ptype_loc; _ } =
  match get_generator_settings_from_attributes ptype_attributes with
  | Error s -> fail ptype_loc s
  | Ok None -> []
  | Ok (Some generator_settings) ->
      generate_sig_decls generator_settings type_name
        (get_param_names ptype_params)

let map_type_decls decls = List.concat_map map_type_decl decls
