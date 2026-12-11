open Ast_406
open Parsetree

(* Physical-equality-preserving shallow AST mapper:
   - Never descends into core_type, pattern, type_declaration, attributes,
     locations, or longidents.
   - Returns the original node (==) whenever no subtree changes, allowing
     zero-copy traversal and skipping re-serialization when unchanged. *)

let rec map_list_phys f = function
  | [] -> []
  | x :: xs as orig ->
      let x' = f x in
      let xs' = map_list_phys f xs in
      if x' == x && xs' == xs then orig else x' :: xs'

let map_opt_phys f = function
  | None -> None
  | Some x as orig ->
      let x' = f x in
      if x' == x then orig else Some x'

let rec map_structure = function
  | [] -> []
  | item :: rest as orig -> (
      match item.pstr_desc with
      | Pstr_type (rec_flag, decls) -> (
          let rest' = map_structure rest in
          match Structure.map_type_decls rec_flag decls with
          | None -> if rest' == rest then orig else item :: rest'
          | Some gen_item -> item :: gen_item :: rest')
      | _ ->
          let item' = map_structure_item item in
          let rest' = map_structure rest in
          if item' == item && rest' == rest then orig else item' :: rest')

and map_structure_item item =
  match item.pstr_desc with
  | Pstr_type _ | Pstr_primitive _ | Pstr_typext _ | Pstr_exception _
  | Pstr_open _ | Pstr_class_type _ | Pstr_attribute _ | Pstr_extension _ ->
      item
  | Pstr_eval (e, attrs) ->
      let e' = map_expression e in
      if e' == e then item else { item with pstr_desc = Pstr_eval (e', attrs) }
  | Pstr_value (rf, vbs) ->
      let vbs' = map_list_phys map_value_binding vbs in
      if vbs' == vbs then item else { item with pstr_desc = Pstr_value (rf, vbs') }
  | Pstr_module mb ->
      let mb' = map_module_binding mb in
      if mb' == mb then item else { item with pstr_desc = Pstr_module mb' }
  | Pstr_recmodule mbs ->
      let mbs' = map_list_phys map_module_binding mbs in
      if mbs' == mbs then item else { item with pstr_desc = Pstr_recmodule mbs' }
  | Pstr_modtype mtd ->
      let mtd' = map_module_type_declaration mtd in
      if mtd' == mtd then item else { item with pstr_desc = Pstr_modtype mtd' }
  | Pstr_include incl ->
      let m' = map_module_expr incl.pincl_mod in
      if m' == incl.pincl_mod then item
      else { item with pstr_desc = Pstr_include { incl with pincl_mod = m' } }
  | Pstr_class _ -> item

and map_signature = function
  | [] -> []
  | item :: rest as orig -> (
      match item.psig_desc with
      | Psig_type (_, decls) -> (
          let rest' = map_signature rest in
          match Signature.map_type_decls decls with
          | [] -> if rest' == rest then orig else item :: rest'
          | gen_items -> item :: (gen_items @ rest'))
      | _ ->
          let item' = map_signature_item item in
          let rest' = map_signature rest in
          if item' == item && rest' == rest then orig else item' :: rest')

and map_signature_item item =
  match item.psig_desc with
  | Psig_value _ | Psig_type _ | Psig_typext _ | Psig_exception _
  | Psig_open _ | Psig_class _ | Psig_class_type _ | Psig_attribute _
  | Psig_extension _ ->
      item
  | Psig_module md ->
      let mt' = map_module_type md.pmd_type in
      if mt' == md.pmd_type then item
      else { item with psig_desc = Psig_module { md with pmd_type = mt' } }
  | Psig_recmodule mds ->
      let mds' =
        map_list_phys
          (fun md ->
            let mt' = map_module_type md.pmd_type in
            if mt' == md.pmd_type then md else { md with pmd_type = mt' })
          mds
      in
      if mds' == mds then item else { item with psig_desc = Psig_recmodule mds' }
  | Psig_modtype mtd ->
      let mtd' = map_module_type_declaration mtd in
      if mtd' == mtd then item else { item with psig_desc = Psig_modtype mtd' }
  | Psig_include incl ->
      let mt' = map_module_type incl.pincl_mod in
      if mt' == incl.pincl_mod then item
      else { item with psig_desc = Psig_include { incl with pincl_mod = mt' } }

and map_module_binding mb =
  let m' = map_module_expr mb.pmb_expr in
  if m' == mb.pmb_expr then mb else { mb with pmb_expr = m' }

and map_module_type_declaration mtd =
  let t' = map_opt_phys map_module_type mtd.pmtd_type in
  if t' == mtd.pmtd_type then mtd else { mtd with pmtd_type = t' }

and map_module_expr me =
  match me.pmod_desc with
  | Pmod_ident _ | Pmod_extension _ -> me
  | Pmod_structure s ->
      let s' = map_structure s in
      if s' == s then me else { me with pmod_desc = Pmod_structure s' }
  | Pmod_functor (name, mt, body) ->
      let mt' = map_opt_phys map_module_type mt in
      let body' = map_module_expr body in
      if mt' == mt && body' == body then me
      else { me with pmod_desc = Pmod_functor (name, mt', body') }
  | Pmod_apply (m1, m2) ->
      let m1' = map_module_expr m1 in
      let m2' = map_module_expr m2 in
      if m1' == m1 && m2' == m2 then me
      else { me with pmod_desc = Pmod_apply (m1', m2') }
  | Pmod_constraint (m, mt) ->
      let m' = map_module_expr m in
      let mt' = map_module_type mt in
      if m' == m && mt' == mt then me
      else { me with pmod_desc = Pmod_constraint (m', mt') }
  | Pmod_unpack e ->
      let e' = map_expression e in
      if e' == e then me else { me with pmod_desc = Pmod_unpack e' }

and map_module_type mt =
  match mt.pmty_desc with
  | Pmty_ident _ | Pmty_alias _ | Pmty_extension _ -> mt
  | Pmty_signature s ->
      let s' = map_signature s in
      if s' == s then mt else { mt with pmty_desc = Pmty_signature s' }
  | Pmty_functor (name, arg, res) ->
      let arg' = map_opt_phys map_module_type arg in
      let res' = map_module_type res in
      if arg' == arg && res' == res then mt
      else { mt with pmty_desc = Pmty_functor (name, arg', res') }
  | Pmty_with (m, cstrs) ->
      let m' = map_module_type m in
      if m' == m then mt else { mt with pmty_desc = Pmty_with (m', cstrs) }
  | Pmty_typeof me ->
      let me' = map_module_expr me in
      if me' == me then mt else { mt with pmty_desc = Pmty_typeof me' }

and map_value_binding vb =
  let e' = map_expression vb.pvb_expr in
  if e' == vb.pvb_expr then vb else { vb with pvb_expr = e' }

and map_case c =
  let g' = map_opt_phys map_expression c.pc_guard in
  let r' = map_expression c.pc_rhs in
  if g' == c.pc_guard && r' == c.pc_rhs then c
  else { c with pc_guard = g'; pc_rhs = r' }

and map_expression e =
  match e.pexp_desc with
  | Pexp_ident _ | Pexp_constant _ | Pexp_new _ | Pexp_unreachable
  | Pexp_extension _ | Pexp_object _ ->
      e
  | Pexp_letmodule (name, me, body) ->
      let me' = map_module_expr me in
      let body' = map_expression body in
      if me' == me && body' == body then e
      else { e with pexp_desc = Pexp_letmodule (name, me', body') }
  | Pexp_pack me ->
      let me' = map_module_expr me in
      if me' == me then e else { e with pexp_desc = Pexp_pack me' }
  | Pexp_let (rf, vbs, body) ->
      let vbs' = map_list_phys map_value_binding vbs in
      let body' = map_expression body in
      if vbs' == vbs && body' == body then e
      else { e with pexp_desc = Pexp_let (rf, vbs', body') }
  | Pexp_function cases ->
      let cases' = map_list_phys map_case cases in
      if cases' == cases then e else { e with pexp_desc = Pexp_function cases' }
  | Pexp_fun (lbl, def, pat, body) ->
      let def' = map_opt_phys map_expression def in
      let body' = map_expression body in
      if def' == def && body' == body then e
      else { e with pexp_desc = Pexp_fun (lbl, def', pat, body') }
  | Pexp_apply (fn, args) ->
      let fn' = map_expression fn in
      let args' =
        map_list_phys
          (fun ((lbl, arg) as pair) ->
            let arg' = map_expression arg in
            if arg' == arg then pair else (lbl, arg'))
          args
      in
      if fn' == fn && args' == args then e
      else { e with pexp_desc = Pexp_apply (fn', args') }
  | Pexp_match (scrut, cases) ->
      let scrut' = map_expression scrut in
      let cases' = map_list_phys map_case cases in
      if scrut' == scrut && cases' == cases then e
      else { e with pexp_desc = Pexp_match (scrut', cases') }
  | Pexp_try (body, cases) ->
      let body' = map_expression body in
      let cases' = map_list_phys map_case cases in
      if body' == body && cases' == cases then e
      else { e with pexp_desc = Pexp_try (body', cases') }
  | Pexp_tuple es ->
      let es' = map_list_phys map_expression es in
      if es' == es then e else { e with pexp_desc = Pexp_tuple es' }
  | Pexp_construct (lid, arg) ->
      let arg' = map_opt_phys map_expression arg in
      if arg' == arg then e else { e with pexp_desc = Pexp_construct (lid, arg') }
  | Pexp_variant (lbl, arg) ->
      let arg' = map_opt_phys map_expression arg in
      if arg' == arg then e else { e with pexp_desc = Pexp_variant (lbl, arg') }
  | Pexp_record (fields, with_e) ->
      let fields' =
        map_list_phys
          (fun ((lid, fe) as pair) ->
            let fe' = map_expression fe in
            if fe' == fe then pair else (lid, fe'))
          fields
      in
      let with_e' = map_opt_phys map_expression with_e in
      if fields' == fields && with_e' == with_e then e
      else { e with pexp_desc = Pexp_record (fields', with_e') }
  | Pexp_field (target, lid) ->
      let target' = map_expression target in
      if target' == target then e
      else { e with pexp_desc = Pexp_field (target', lid) }
  | Pexp_setfield (target, lid, v) ->
      let target' = map_expression target in
      let v' = map_expression v in
      if target' == target && v' == v then e
      else { e with pexp_desc = Pexp_setfield (target', lid, v') }
  | Pexp_array es ->
      let es' = map_list_phys map_expression es in
      if es' == es then e else { e with pexp_desc = Pexp_array es' }
  | Pexp_ifthenelse (c, t, f) ->
      let c' = map_expression c in
      let t' = map_expression t in
      let f' = map_opt_phys map_expression f in
      if c' == c && t' == t && f' == f then e
      else { e with pexp_desc = Pexp_ifthenelse (c', t', f') }
  | Pexp_sequence (e1, e2) ->
      let e1' = map_expression e1 in
      let e2' = map_expression e2 in
      if e1' == e1 && e2' == e2 then e
      else { e with pexp_desc = Pexp_sequence (e1', e2') }
  | Pexp_while (c, b) ->
      let c' = map_expression c in
      let b' = map_expression b in
      if c' == c && b' == b then e else { e with pexp_desc = Pexp_while (c', b') }
  | Pexp_for (p, e1, e2, d, b) ->
      let e1' = map_expression e1 in
      let e2' = map_expression e2 in
      let b' = map_expression b in
      if e1' == e1 && e2' == e2 && b' == b then e
      else { e with pexp_desc = Pexp_for (p, e1', e2', d, b') }
  | Pexp_constraint (inner, ty) ->
      let inner' = map_expression inner in
      if inner' == inner then e
      else { e with pexp_desc = Pexp_constraint (inner', ty) }
  | Pexp_coerce (inner, t1, t2) ->
      let inner' = map_expression inner in
      if inner' == inner then e
      else { e with pexp_desc = Pexp_coerce (inner', t1, t2) }
  | Pexp_send (inner, m) ->
      let inner' = map_expression inner in
      if inner' == inner then e else { e with pexp_desc = Pexp_send (inner', m) }
  | Pexp_setinstvar (lbl, inner) ->
      let inner' = map_expression inner in
      if inner' == inner then e
      else { e with pexp_desc = Pexp_setinstvar (lbl, inner') }
  | Pexp_override fields ->
      let fields' =
        map_list_phys
          (fun ((lbl, fe) as pair) ->
            let fe' = map_expression fe in
            if fe' == fe then pair else (lbl, fe'))
          fields
      in
      if fields' == fields then e else { e with pexp_desc = Pexp_override fields' }
  | Pexp_letexception (ec, body) ->
      let body' = map_expression body in
      if body' == body then e
      else { e with pexp_desc = Pexp_letexception (ec, body') }
  | Pexp_assert inner ->
      let inner' = map_expression inner in
      if inner' == inner then e else { e with pexp_desc = Pexp_assert inner' }
  | Pexp_lazy inner ->
      let inner' = map_expression inner in
      if inner' == inner then e else { e with pexp_desc = Pexp_lazy inner' }
  | Pexp_poly (inner, ty) ->
      let inner' = map_expression inner in
      if inner' == inner then e else { e with pexp_desc = Pexp_poly (inner', ty) }
  | Pexp_newtype (t, body) ->
      let body' = map_expression body in
      if body' == body then e else { e with pexp_desc = Pexp_newtype (t, body') }
  | Pexp_open (ov, lid, body) ->
      let body' = map_expression body in
      if body' == body then e
      else { e with pexp_desc = Pexp_open (ov, lid, body') }

module Ast_406 = Ast_406
module Ast_helper = Ast_helper
module Utils = Utils

let structure_mapper = map_structure
let signature_mapper = map_signature
