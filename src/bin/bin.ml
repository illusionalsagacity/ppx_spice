open Ppx_spice
open Ast_406

let magic_impl = Config.ast_impl_magic_number
let magic_intf = Config.ast_intf_magic_number
let magic_len = 12

(* Fast, zero-allocation scan for OCaml Marshal PREFIX_SMALL_STRING encodings of
   the three @spice trigger attributes:
   - "spice"        (len 5  -> 0x25 "spice")
   - "spice.encode" (len 12 -> 0x2c "spice.encode")
   - "spice.decode" (len 12 -> 0x2c "spice.decode")

   In OCaml's Marshal wire format, strings with length < 32 are always emitted
   verbatim on first occurrence with header byte (0x20 + len). If none of these
   three byte patterns appear anywhere in the binary AST, the file cannot
   contain a @spice / @spice.encode / @spice.decode attribute. *)
let matches_at (buf : bytes) (pos : int) (pat : string) : bool =
  let plen = String.length pat in
  let rec loop i =
    if i = plen then true
    else if Bytes.unsafe_get buf (pos + i) = String.unsafe_get pat i then
      loop (i + 1)
    else false
  in
  loop 0

(* Single-pass, zero-allocation scan over the binary AST bytes. *)
let has_spice_attr (buf : bytes) (len : int) : bool =
  let limit5 = len - 6 in
  let limit12 = len - 13 in
  let rec scan i =
    if i > limit5 then false
    else
      let c = Bytes.unsafe_get buf i in
      if c = '\x25' then
        if matches_at buf (i + 1) "spice" then true else scan (i + 1)
      else if c = '\x2c' && i <= limit12 then
        if
          matches_at buf (i + 1) "spice.encode"
          || matches_at buf (i + 1) "spice.decode"
        then true
        else scan (i + 1)
      else scan (i + 1)
  in
  scan magic_len

let read_file_bytes (path : string) : bytes =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () ->
      let len = in_channel_length ic in
      let buf = Bytes.create len in
      really_input ic buf 0 len;
      buf)

(* close_out (not close_out_noerr) on success, so a failed flush (e.g. a full
   disk) fails the PPX instead of handing bsc a truncated AST. *)
let write_file_bytes (path : string) (buf : bytes) : unit =
  let oc = open_out_bin path in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () ->
      output_bytes oc buf;
      close_out oc)

let write_ast (path : string) (magic : string) (input_name : string) ast : unit
    =
  let oc = open_out_bin path in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () ->
      output_string oc magic;
      Marshal.to_channel oc input_name [];
      Marshal.to_channel oc ast [];
      close_out oc)

let rewrite_file (infile : string) (outfile : string) : unit =
  let buf = read_file_bytes infile in
  let len = Bytes.length buf in
  if len < magic_len then (
    Printf.eprintf "File \"%s\", line 1:\nError: Expected a binary AST as input\n"
      infile;
    exit 1);
  let magic = Bytes.sub_string buf 0 magic_len in
  let is_impl = String.equal magic magic_impl in
  let is_intf = (not is_impl) && String.equal magic magic_intf in
  if not (is_impl || is_intf) then (
    Printf.eprintf
      "File \"%s\", line 1:\n\
       Error: Unsupported binary AST magic \"%s\" (expected %s or %s)\n"
      infile magic magic_impl magic_intf;
    exit 1);
  (* Tier-1 fast path: no @spice attribute bytes anywhere in the binary AST *)
  if not (has_spice_attr buf len) then write_file_bytes outfile buf
  else (
    (* Tune GC for short-lived PPX runs on larger ASTs *)
    if len > 32768 then (
      let c = Gc.get () in
      Gc.set { c with minor_heap_size = 2 * 1024 * 1024; space_overhead = 200 });
    let input_name : string = Marshal.from_bytes buf magic_len in
    let ast_offset = magic_len + Marshal.total_size buf magic_len in
    if is_impl then (
      let ast : Parsetree.structure = Marshal.from_bytes buf ast_offset in
      let ast' =
        try structure_mapper ast
        with Utils.Spice_error (loc, msg) -> [ Ast_helper.Str.error loc msg ]
      in
      (* Tier-2 fast path: AST physically unchanged, skip re-serialization *)
      if ast' == ast then write_file_bytes outfile buf
      else write_ast outfile magic_impl input_name ast')
    else
      let ast : Parsetree.signature = Marshal.from_bytes buf ast_offset in
      let ast' =
        try signature_mapper ast
        with Utils.Spice_error (loc, msg) -> [ Ast_helper.Sig.error loc msg ]
      in
      if ast' == ast then write_file_bytes outfile buf
      else write_ast outfile magic_intf input_name ast')

let () =
  let argc = Array.length Sys.argv in
  if argc = 2 && (Sys.argv.(1) = "-help" || Sys.argv.(1) = "--help") then (
    Printf.printf "Usage: %s <infile> <outfile>\n" Sys.argv.(0);
    exit 0)
  else if argc >= 3 then
    rewrite_file Sys.argv.(argc - 2) Sys.argv.(argc - 1)
  else (
    Printf.eprintf "Usage: %s <infile> <outfile>\n" Sys.argv.(0);
    exit 2)
