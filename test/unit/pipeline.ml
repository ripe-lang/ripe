(* SPDX-License-Identifier: Apache-2.0 *)

let parse_src src =
  let lexbuf = Ripe.Lexer.lexbuf_of_string src in
  try Ripe.Parser.parse Ripe.Lexer.read lexbuf with Ripe.Parser.Failed -> []

let parse src = fst (Diag.run_stage (fun () -> parse_src src))

let front_src src =
  Diag.fresh ();
  let decls = parse_src src in
  (decls, Ripe.Resolve.resolve decls)

let resolve_src src =
  let decls, uses = front_src src in
  (decls, fst (Diag.finish uses))

let check_src src =
  let decls, uses = front_src src in
  Diag.finish (Ripe.Sema.analyze uses decls)

let run_parse src =
  try
    ignore (parse src);
    print_endline "ok"
  with Ripe.Diagnostic.Errors diags -> List.iter (Diag.render src) diags

let only_func_body src =
  match parse src with
  | [ Ripe.Ast.Bind b ] -> (
      match Ripe.Ast.bind_value b with
      | Some { edesc = Lambda l; _ } -> Some l.lambda_body
      | _ -> None)
  | _ -> None

(* This wraps src in `return ...` so callers can write bare expressions *)
let parse_expr src =
  let wrapped = "_f :: fn() { return " ^ src ^ " };" in
  try
    match only_func_body wrapped with
    | Some [ { edesc = Return (Some e); _ } ] ->
        print_endline (Dump.dump_expr e)
    | _ -> print_endline "<parse_expr: unexpected shape>"
  with Ripe.Diagnostic.Errors diags -> List.iter (Diag.render wrapped) diags

let parse_body src =
  try
    match only_func_body src with
    | Some body -> print_endline (Dump.dump_block body)
    | None -> print_endline "<parse_body: unexpected shape>"
  with Ripe.Diagnostic.Errors diags -> List.iter (Diag.render src) diags

let run_src src =
  try
    let _, warns = check_src src in
    List.iter (Diag.render src) warns;
    print_endline "ok"
  with Ripe.Diagnostic.Errors diags -> List.iter (Diag.render src) diags
