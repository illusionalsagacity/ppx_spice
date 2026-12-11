open Ast_406
open Asttypes
open Parsetree
open Ast_helper
open Codecs
open Utils

(** For parameterized types, wrap the codec expression with function parameters
    for each type parameter's codec. Sets the correct arity for uncurried calls.

    e.g., for [type t<'a, 'b>], generates encoder with signature:
    [('a => Js.Json.t, 'b => Js.Json.t) => t<'a, 'b> => Js.Json.t] *)
let add_params param_names expr =
  (* Eta-expand into an arity-1 function so the codec is uncurried even when
     the generator produced a plain [fun]. *)
  let expr =
    Utils.expr_func ~arity:1 (Exp.fun_ Nolabel None pat_v (apply1_uapp expr exp_v))
  in
  match param_names with
  | [] -> expr
  | _ ->
      let num_params, with_params =
        List.fold_right
          (fun s (count, acc) ->
            let pat = Pat.var (mknoloc s) in
            (count + 1, Exp.fun_ Nolabel None pat acc))
          param_names (0, expr)
      in
      Utils.expr_func ~arity:num_params with_params

let generate_codec_decls type_name param_names (encoder, decoder) =
  let vbs =
    match decoder with
    | None -> []
    | Some decoder ->
        let decoder_pat = Pat.var (mknoloc (type_name ^ decoder_func_suffix)) in
        let decoder_param_names =
          List.map (fun s -> decoder_var_prefix ^ s) param_names
        in
        [ Vb.mk decoder_pat (add_params decoder_param_names decoder) ]
  in
  match encoder with
  | None -> vbs
  | Some encoder ->
      let encoder_pat = Pat.var (mknoloc (type_name ^ encoder_func_suffix)) in
      let encoder_param_names =
        List.map (fun s -> encoder_var_prefix ^ s) param_names
      in
      Vb.mk encoder_pat (add_params encoder_param_names encoder) :: vbs

let map_type_decl decl =
  let {
    ptype_attributes;
    ptype_name = { txt = type_name; _ };
    ptype_manifest;
    ptype_params;
    ptype_loc;
    ptype_kind;
    _;
  } =
    decl
  in
  match get_generator_settings_from_attributes ptype_attributes with
  | Ok None -> []
  | Error s -> fail ptype_loc s
  | Ok (Some generator_settings) -> (
      let is_unboxed =
        match get_attribute_by_name ptype_attributes "unboxed" with
        | Ok (Some _) -> true
        | _ -> false
      in
      match (ptype_manifest, ptype_kind) with
      | None, Ptype_abstract ->
          fail ptype_loc "Can't generate codecs for unspecified type"
      | Some { ptyp_desc = Ptyp_variant (row_fields, _, _); _ }, Ptype_abstract ->
          generate_codec_decls type_name
            (get_param_names ptype_params)
            (Polyvariants.generate_codecs generator_settings row_fields
               is_unboxed)
      | Some manifest, _ ->
          generate_codec_decls type_name
            (get_param_names ptype_params)
            (generate_codecs generator_settings manifest)
      | None, Ptype_variant decls ->
          generate_codec_decls type_name
            (get_param_names ptype_params)
            (Variants.generate_codecs generator_settings decls is_unboxed)
      | None, Ptype_record decls ->
          generate_codec_decls type_name
            (get_param_names ptype_params)
            (Records.generate_codecs generator_settings decls is_unboxed)
      | _ -> fail ptype_loc "This type is not handled by spice")

let map_type_decls rec_flag decls =
  let value_bindings = List.concat_map map_type_decl decls in
  match value_bindings with
  | [] -> None
  | vbs -> Some (Str.value rec_flag vbs)
