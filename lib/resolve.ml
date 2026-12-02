(* SPDX-License-Identifier: Apache-2.0 *)

open Ast

(* A name is interned so a scope lookup is an int compare *)
module Names = Hashtbl.Make (struct
  type t = name

  let equal a b = a = b
  let hash t = t
end)

type namespace = Symbol.t Names.t

(* A type, a fn and a value share one set of names like Swift *)
type scope = { names : namespace; parent : scope option }

(* The shadowed table keeps what a callee would have found if a value hadn't taken the name *)
type t = {
  syms : Symbol.t Span.Table.t;
  shadowed : Symbol.t Span.Table.t;
  prelude : scope;
  mutable local_decls : decl list;
}

type state = {
  out : t;
  top : scope;
  scope : scope;
  value_boundary : scope option;
  next_id : Symbol.id ref;
  unread : Symbol.t Symbol.Table.t;
}

let new_scope parent = { names = Names.create 16; parent }

(* A builtin sits in the outermost scope so a program can shadow it like any name *)
let make_output () =
  let prelude = new_scope None in
  List.iteri
    (fun i (name, _) ->
      (* We go negative so a builtin never grabs an id the program wants *)
      let id = (Symbol.unresolved_key :> int) - 1 - i in
      Names.replace prelude.names (Interner.intern name)
        {
          Symbol.id;
          name;
          link_name = name;
          kind = Symbol.Type;
          entry_point = false;
          span = dummy_span;
          name_span = dummy_span;
        })
    Types.builtins;
  {
    syms = Span.Table.create 16;
    shadowed = Span.Table.create 16;
    prelude;
    local_decls = [];
  }

(* This is the `--emit resolve` output *)
let dump r =
  let entries =
    Span.Table.to_seq r.syms |> List.of_seq
    |> List.sort (fun (a, _) (b, _) -> compare a b)
    |> List.map (fun (sp, s) ->
        Printf.sprintf "(%d,%d) -> #%d %s %s\n" (Span.lo sp) (Span.hi sp)
          s.Symbol.id
          (Symbol.show_kind s.Symbol.kind)
          s.Symbol.name)
    |> String.concat ""
  in
  "Resolver output\n\n\
   Each line maps a source byte range to its definition.\n\
   * (start,end): source byte range\n\
   * #id: declaration ID\n\
   * #-id: built in declaration\n\
   * kind name: resolved definition\n\n" ^ entries

let sym_at r span =
  match Span.Table.find_opt r.syms span with
  | Some s -> s
  | None -> Diagnostic.ice ~span "no symbol resolved here"

let sym_at_opt r span = Span.Table.find_opt r.syms span
let shadowed_at r span = Span.Table.find_opt r.shadowed span
let keyname_of s = Keyname.make (Symbol.key s) s.Symbol.name
let local_decls r = List.rev r.local_decls

let builtins r =
  List.map
    (fun (name, builtin) ->
      (Symbol.key (Names.find r.prelude.names (Interner.intern name)), builtin))
    Types.builtins

let main_name = Interner.intern "main"

let mint st kind name span link_name name_span =
  let id = !(st.next_id) in
  st.next_id := id + 1;
  let sym =
    {
      Symbol.id;
      name = Interner.text name;
      link_name;
      kind;
      entry_point = kind = Symbol.Func && name = main_name;
      span;
      name_span;
    }
  in
  Span.Table.replace st.out.syms span sym;
  sym

(* The inner state goes out of scope with the block so none can stay open *)
let enter_scope st = { st with scope = new_scope (Some st.scope) }

let declare_fresh st kind name span =
  let sym = mint st kind name span (Interner.text name) span in
  if kind = Symbol.Local then
    Symbol.Table.replace st.unread (Symbol.key sym) sym;
  Names.replace st.scope.names name sym

(* The innermost scope holds params and top level body binders *)
let declare_local st kind name span =
  (* A block declares a name once and only an inner block can hide it *)
  match Names.find_opt st.scope.names name with
  | Some prev ->
      Diagnostic.emit
        (Diagnostic.error span "already defined"
        |> Diagnostic.secondary prev.Symbol.name_span "previous definition here"
        );
      (* The repeat still takes the name so later uses don't pile on errors,
         and the first one leaves the unused check since the repeat is the mistake *)
      Symbol.Table.remove st.unread (Symbol.key prev);
      declare_fresh st kind name span
  | None -> declare_fresh st kind name span

let declare_in table st kind ident span link_name =
  match Names.find_opt table ident.value with
  | Some prev ->
      Diagnostic.emit
        (Diagnostic.error ident.span "already defined"
        |> Diagnostic.secondary prev.Symbol.name_span "previous definition here"
        );
      (* The repeat stays out of the scope but still gets a key so its body is checked *)
      ignore (mint st kind ident.value span link_name ident.span)
  | None ->
      Names.replace table ident.value
        (mint st kind ident.value span link_name ident.span)

(* Only a statement can bind a hole so a function, type or top level value always has a name *)
let item_name b =
  match b.bind_target with
  | BindName name -> name
  | BindHole span -> Diagnostic.ice ~span "an item bound a hole"

(* A body's functions and types go in first so a call can come before them *)
let declare_local_bound st b kind =
  let name = item_name b in
  let text = Interner.text name.value in
  let link_name =
    match kind with
    | Symbol.LocalFunc -> Printf.sprintf "_Rlocal%d_%s" !(st.next_id) text
    | _ -> text
  in
  declare_in st.scope.names st kind name b.bind_span link_name;
  st.out.local_decls <- Bind b :: st.out.local_decls

(* A type is a value too so a binding's value says what it binds *)
type bound = Item of Symbol.kind | Named of name | Value

let bound_of b =
  match (b.bind_form, bind_value b) with
  | Typed ({ edesc = Ident t; _ }, _), _ when Interner.text t = "Type" ->
      Item Symbol.Type
  | _, Some { edesc = Lambda _; _ } -> Item Symbol.Func
  | _, Some { edesc = Extern _; _ } -> Item Symbol.Extern
  | _, Some { edesc = StructType _ | EnumType _ | FuncType _; _ } ->
      Item Symbol.Type
  (* A type applied to arguments like Array(Int32, 3) is still a type *)
  | _, Some { edesc = Ident n | Call ({ edesc = Ident n; _ }, _); _ } -> Named n
  | _ -> Value

(* A top level name can point at one declared later so the chain is
   followed first, and a loop is a value so the init check reports it *)
let top_kind decls =
  let table = Names.create 16 in
  List.iter
    (fun (Bind b) ->
      let name = (item_name b).value in
      if not (Names.mem table name) then Names.replace table name (bound_of b))
    decls;
  let rec is_type seen n =
    (not (List.mem n seen))
    &&
    match Names.find_opt table n with
    | Some (Item Symbol.Type) -> true
    | Some (Named m) -> is_type (n :: seen) m
    | Some _ -> false
    | None -> List.mem_assoc (Interner.text n) Types.builtins
  in
  fun b ->
    match bound_of b with
    | Item kind -> kind
    | Named n when is_type [ (item_name b).value ] n -> Symbol.Type
    | Named _ | Value -> Symbol.Global

let rec find_up pick scope =
  match (pick scope, scope.parent) with
  | None, Some parent -> find_up pick parent
  | found, _ -> found

type lookup = Found of Symbol.t | Captured of Symbol.t | Missing

(* A lookup past a fn's own scopes only sees an item or a global *)
let find st name =
  let rec go outside scope =
    let outside = outside || Option.exists (( == ) scope) st.value_boundary in
    match (Names.find_opt scope.names name, scope.parent) with
    | Some sym, _ when outside && Symbol.is_local sym.Symbol.kind ->
        Captured sym
    | Some sym, _ -> Found sym
    | None, Some parent -> go outside parent
    | None, None -> Missing
  in
  go false st.scope

let use_symbol st span sym =
  Symbol.Table.remove st.unread (Symbol.key sym);
  Span.Table.replace st.out.syms span sym

(* A change isn't a read so a name that's only ever changed is still unread *)
let write_to st name span =
  match find st name with
  | Found sym -> Span.Table.replace st.out.syms span sym
  | Captured _ | Missing -> ()

(* A plain = only changes a name its own function already has *)
let own_var st name =
  match find st name with
  | Found sym -> Symbol.is_local sym.Symbol.kind
  | Captured _ | Missing -> false

let local_kind st b =
  match (b.bind_target, bound_of b) with
  | BindHole _, _ -> None
  | BindName name, _ when b.bind_plain && own_var st name.value -> None
  | _, Item Symbol.Func -> Some Symbol.LocalFunc
  | _, Item Symbol.Type -> Some Symbol.LocalType
  | _, Item kind -> Some kind
  | _, Named n -> (
      match find st n with
      | (Found sym | Captured sym)
        when sym.Symbol.kind = Symbol.Type || sym.Symbol.kind = Symbol.LocalType
        ->
          Some Symbol.LocalType
      | _ -> None)
  | _, Value -> None

(* The semantic pass reports what's wrong so a value is kept to say what it is *)
let use_struct_lit_name st name span =
  match find st name with
  | Found sym | Captured sym -> use_symbol st span sym
  | Missing -> ()

(* A type is a value too so semantic analysis says where it can't go *)
let use st what name span =
  match find st name with
  | Found sym -> use_symbol st span sym
  | Captured sym ->
      (* The refused capture still counts as a read so its error stays the only one *)
      Symbol.Table.remove st.unread (Symbol.key sym);
      Diagnostic.emit (Diagnostic.error span "cannot capture variable");
      ignore (mint st Symbol.Error name span (Interner.text name) span)
  | Missing ->
      Diagnostic.emit (Diagnostic.error span "undefined %s" what);
      ignore (mint st Symbol.Error name span (Interner.text name) span)

(* The Color.Red form puts a type name where a value usually goes *)
let rec resolve_path st p =
  let { value = name; span } = Nonempty.hd p.owner in
  (* A nearer value wins so a local named str isn't the builtin type *)
  use st "variable" name span

(* A call keeps the visible value and remembers a shadowed function for type checking *)
and resolve_expr st e =
  match e.edesc with
  | Ident name -> use st "variable" name e.espan
  | Call ({ edesc = Ident name; espan = span }, args) ->
      begin match find st name with
      | Found sym ->
          let func s =
            match Names.find_opt s.names name with
            | Some sym when Symbol.is_func sym.Symbol.kind -> Some sym
            | _ -> None
          in
          if not (Symbol.is_func sym.Symbol.kind) then
            Option.iter
              (Span.Table.replace st.out.shadowed span)
              (find_up func st.scope);
          use_symbol st span sym
      | Captured _ | Missing -> use st "function" name span
      end;
      List.iter (resolve_expr st) args
  | Call (callee, args) ->
      resolve_expr st callee;
      List.iter (resolve_expr st) args
  | BinOp (_, l, r)
  | Assign (_, l, r)
  | Range (l, r)
  | RangeInclusive (l, r)
  | Index (l, r) ->
      resolve_expr st l;
      resolve_expr st r
  | UnOp (_, e) | FieldAccess (e, _) -> resolve_expr st e
  | Path segs -> resolve_path st segs
  | Cast (ty, inner) ->
      resolve_typ st ty;
      resolve_expr st inner
  | SizeOf ty -> resolve_typ st ty
  | ArrayLit elems -> List.iter (resolve_expr st) elems
  | StructLit (name, fields) ->
      Option.iter
        (fun { value; span } -> use_struct_lit_name st value span)
        name;
      List.iter (fun (_, e) -> resolve_expr st e) fields
  | Block body -> resolve_block st body
  | Match (scrutinee, arms) ->
      resolve_expr st scrutinee;
      List.iter (resolve_arm st) arms
  | If (branches, else_body) ->
      List.iter
        (fun (cond, { value = body; _ }) ->
          resolve_expr st cond;
          resolve_block st body)
        branches;
      Option.iter (fun { value = b; _ } -> resolve_block st b) else_body
  | Loop (_, _, body) -> resolve_block st body
  | For (_, { value = name; span = nspan }, iter, body) ->
      resolve_expr st iter;
      let st = enter_scope st in
      declare_local st Symbol.ForVar name nspan;
      resolve_block_contents st body
  | Binding b when Span.Table.mem st.out.syms b.bind_span ->
      resolve_binding st b
  | Binding ({ bind_target = BindHole _; _ } as b) -> resolve_binding st b
  | Binding ({ bind_target = BindName name; _ } as b) ->
      resolve_binding st b;
      if b.bind_plain && own_var st name.value then
        write_to st name.value name.span
      else declare_local st Symbol.Local name.value name.span
  | Return e | Break (_, e) -> Option.iter (resolve_expr st) e
  | Lambda l ->
      let name = Interner.intern "fn" in
      let link_name = Printf.sprintf "_Rlambda%d" !(st.next_id) in
      ignore (mint st Symbol.LocalFunc name e.espan link_name e.espan);
      resolve_lambda st l
  | FuncType (_, ps, ret) ->
      List.iter (resolve_typ st) ps;
      resolve_typ st ret
  | StructType fields -> List.iter (fun f -> resolve_typ st f.field_typ) fields
  | EnumType variants ->
      List.iter (fun v -> List.iter (resolve_typ st) v.variant_payload) variants
  | Int _ | Float _ | Bool _ | Char _ | String _ | Unit | Hole | Extern _
  | RangeFull | DotVariant _ | Continue _ ->
      ()

(* A binding belongs to the arm it was written in so the scope opens first *)
and resolve_arm st a =
  let st = enter_scope st in
  resolve_pattern st a.pat;
  resolve_block_contents st a.arm_body.value

and resolve_pattern st p =
  match p.pdesc with
  | PatWild -> ()
  | PatValue e -> resolve_expr st e
  | PatBind name -> declare_local st Symbol.MatchBind name p.pspan
  | PatVariant (callee, subs) ->
      resolve_expr st callee;
      List.iter (resolve_pattern st) subs

(* A bare name is the one thing a type position reads differently *)
and resolve_typ st t =
  match t.edesc with
  | Ident name -> use st "type" name t.espan
  | Call (callee, args) ->
      resolve_typ st callee;
      List.iter (resolve_expr st) args
  | _ -> resolve_expr st t

(* An item's value reads as a fn or a type and anything else as a value *)
and resolve_binding st b =
  let item =
    match Span.Table.find_opt st.out.syms b.bind_span with
    | Some sym -> sym.Symbol.kind <> Symbol.Global
    | None -> false
  in
  let resolve_value e =
    match (item, e.edesc) with
    | true, Lambda l -> resolve_lambda st l
    | true, _ -> resolve_typ st e
    | false, _ -> resolve_expr st e
  in
  match b.bind_form with
  | Typed (t, e) ->
      resolve_typ st t;
      resolve_value e
  | Inferred e -> resolve_value e
  | Declared t -> resolve_typ st t

and resolve_block_contents st body =
  List.iter
    (function
      | { edesc = Binding b; _ } ->
          Option.iter (declare_local_bound st b) (local_kind st b)
      | _ -> ())
    body;
  List.iter (resolve_expr st) body

and resolve_block st body = resolve_block_contents (enter_scope st) body

(* A fn can't see the enclosing body's variables *)
and resolve_lambda st l =
  let st = enter_scope { st with value_boundary = Some st.scope } in
  List.iter
    (fun p ->
      resolve_typ st p.param_typ;
      declare_local st Symbol.Param p.param_name.value p.param_span)
    l.lambda_params;
  Option.iter (resolve_typ st) l.lambda_ret;
  resolve_block_contents st l.lambda_body

let report_unread st =
  Symbol.Table.to_seq_values st.unread
  |> List.of_seq
  |> List.sort (fun a b -> compare a.Symbol.span b.Symbol.span)
  |> List.iter (fun sym ->
      Diagnostic.emit (Diagnostic.error sym.Symbol.name_span "unused variable"))

(* A top level name lands first so a body can forward reference *)
let declare_decl st kind_of (Bind b) =
  let name = item_name b in
  declare_in st.top.names st (kind_of b) name b.bind_span
    (Interner.text name.value)

let resolve decls =
  let out = make_output () in
  let top = new_scope (Some out.prelude) in
  let st =
    {
      out;
      top;
      scope = top;
      value_boundary = None;
      next_id = ref 0;
      unread = Symbol.Table.create 16;
    }
  in
  List.iter (declare_decl st (top_kind decls)) decls;
  List.iter (fun (Bind b) -> resolve_binding st b) decls;
  report_unread st;
  out
