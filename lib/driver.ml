(* SPDX-License-Identifier: Apache-2.0 *)

type stage = Tokens | Ast | Resolve | Tast | Check | Asm | Obj | Bin

let stage_name : stage -> string = function
  | Tokens -> "tokens"
  | Ast -> "ast"
  | Resolve -> "resolve"
  | Tast -> "tast"
  | Check -> "check"
  | Asm -> "asm"
  | Obj -> "obj"
  | Bin -> "bin"

let read_file filename = In_channel.with_open_bin filename In_channel.input_all

let use_color () =
  match Sys.getenv_opt "NO_COLOR" with
  | Some value when not (String.is_empty value) -> false
  | _ -> Unix.isatty Unix.stderr

let die ?(code = 2) msg =
  let label =
    Diagnostic.severity_label ~color:(use_color ()) Diagnostic.Error
  in
  Printf.eprintf "%s: %s\n" label msg;
  exit code

let dump_tokens read lexbuf =
  let buf = Buffer.create 256 in
  let rec loop () =
    let t, _ = read lexbuf in
    Buffer.add_string buf (Tokens.show_token t);
    Buffer.add_char buf '\n';
    if t <> Tokens.EOF then loop ()
  in
  loop ();
  Buffer.contents buf

let render_program program diags =
  let ctx =
    {
      Diagnostic.sm = program.Program.source_map;
      filename = program.Program.filename;
      color = use_color ();
    }
  in
  List.iter (fun d -> Printf.eprintf "%s" (Diagnostic.render ctx d)) diags

let file_tokens filename =
  if not (Sys.file_exists filename) then
    die (Printf.sprintf "no such file: %s" filename);
  let src = read_file filename in
  if not (String.is_valid_utf_8 src) then
    die (Printf.sprintf "not valid UTF-8: %s" filename);
  dump_tokens Lexer.read (Lexer.of_string src)

let load filename =
  try Program.load filename with
  | Sys_error _ -> die (Printf.sprintf "no such file: %s" filename)
  | Program.InvalidUtf8 name -> die (Printf.sprintf "not valid UTF-8: %s" name)
  | Program.SourceTooLarge name ->
      die
        (Printf.sprintf "file too large: %s (over %d bytes)" name
           Span.max_offset)

let render_and_exit_if_failed program =
  let failed = Diagnostic.has_errors () in
  render_program program (Diagnostic.take ());
  if failed then exit 1

module Output = struct
  type t = Stdout | File of string

  let make = function "" -> Stdout | filename -> File filename

  let text output s =
    match output with
    | Stdout -> print_string s
    | File filename ->
        Out_channel.with_open_text filename (fun oc -> output_string oc s)
end

(* Every stage is a possible stopping point so we bail once we hit the target *)
let compile stage ~out _libraries filename =
  let output = Output.make out in
  if stage = Tokens then begin
    Output.text output (file_tokens filename);
    exit 0
  end;

  let program = load filename in
  let stop_at target emit =
    if stage = target then begin
      emit ();
      render_and_exit_if_failed program;
      raise Exit
    end
  in
  try
    stop_at Ast (fun () ->
        Output.text output
          (String.concat "\n" (List.map Ast.show_decl program.Program.decls)
          ^ "\n"));
    let decls = program.Program.decls in
    let uses = Resolve.resolve decls in
    stop_at Resolve (fun () -> Output.text output (Resolve.dump uses));
    let tdecls = Sema.analyze uses decls in
    let emit_check_result () =
      if not (Diagnostic.has_errors ()) then
        Output.text output "typecheck: ok\n"
    in
    stop_at Check emit_check_result;
    stop_at Tast (fun () ->
        Output.text output
          (String.concat "\n" (List.map Tast.show_tdecl tdecls) ^ "\n"));
    render_and_exit_if_failed program;
    (* The test runner keeps unsupported cases apart from real failures *)
    die ~code:3 "no backend yet"
  with
  | Exit -> ()
  | Platform.UnknownHost -> die "cannot determine host platform"
  | Config.ToolNotFound (environment, path) ->
      die (environment ^ " not found: " ^ path)
  | Config.NoToolchain host -> die ("no toolchain for " ^ host)
  | Sys_error msg -> die msg
  | Diagnostic.Errors ds ->
      render_program program ds;
      exit 1

(* An ICE has no span so the empty source never gets read *)
let ice msg =
  let ctx =
    { Diagnostic.sm = Sourcemap.create ""; filename = ""; color = use_color () }
  in
  prerr_string (Diagnostic.render ctx (Diagnostic.internal None msg));
  exit 1
