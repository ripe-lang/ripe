(* SPDX-License-Identifier: Apache-2.0 *)

open Ripe
open Types
open Fake

let point = struct_ty 1 "Point"
let other = struct_ty 2 "Other"

let show_compatible ~want ~got =
  print_binary_pred "accepts" want got (Typred.compatible ~want ~got)

let show_widening ~src ~tgt =
  print_binary_pred "widens to" src tgt (Typred.widens_to ~src ~tgt)

let show_cast ~src ~tgt =
  print_binary_pred "casts to" src tgt (Typred.cast_ok ~src ~tgt)

let operand_tys = [ TInt I32; TFloat F64; TBool; TChar; TStr; point; TUnit ]

let show_binop op name =
  List.iter
    (fun ty -> print_unary_pred name ty (Typred.binop_accepts op ty))
    operand_tys;
  print_newline ()

(* The typed nodes are built by hand so an lvalue check needs no front end *)
let binding name ty =
  let s = Fake.symbol Symbol.Local name 10 in
  Tast.mk Span.dummy ty (Tast.TIdent s)

let field base index ty =
  Tast.mk Span.dummy ty (Tast.TFieldAccess (base, index))

let index base ty =
  let zero = Tast.mk Span.dummy (TInt Usize) (Tast.TIntLit 0L) in
  Tast.mk Span.dummy ty (Tast.TIndex (base, zero))

let place what te =
  Printf.printf "%s lvalue %b root %s (%s)\n" what (Typred.is_lvalue te)
    (match Typred.root_binding te with
    | Some s -> s.Symbol.name
    | None -> "none")
    (match Typred.root_lvalue te with
    | Some root -> show_ty root.Tast.ty
    | None -> "none")

let%expect_test "typred: never fits anywhere" =
  show_compatible ~want:(TInt I32) ~got:TNever;
  show_compatible ~want:TNever ~got:(TInt I32);
  show_compatible ~want:TStr ~got:TNever;
  [%expect
    {|
    Int32 accepts Never = true
    Never accepts Int32 = false
    String accepts Never = true
    |}]

let%expect_test "typred: an error type swallows any mismatch" =
  show_compatible ~want:TError ~got:(TInt I32);
  show_compatible ~want:(TInt I32) ~got:TError;
  show_compatible ~want:(TArray (TError, 2)) ~got:(TArray (TStr, 2));
  [%expect
    {|
    <unknown type> accepts Int32 = true
    Int32 accepts <unknown type> = true
    Array(<unknown type>, 2) accepts Array(String, 2) = true
    |}]

let%expect_test "typred: an array needs the same length" =
  show_compatible ~want:(TArray (TInt I32, 4)) ~got:(TArray (TInt I32, 5));
  [%expect {|
    Array(Int32, 4) accepts Array(Int32, 5) = false
    |}]

let%expect_test "typred: a fn matches on abi, params and result" =
  let f abi ps r = func_ty ps r abi Fixed in
  let show ~want ~got =
    let spell t =
      match t with
      | TFunc { sig_abi = abi; _ } ->
          Printf.sprintf "%s %s" (show_func_abi abi) (show_ty t)
      | t -> show_ty t
    in
    Printf.printf "%s accepts %s = %b\n" (spell want) (spell got)
      (Typred.compatible ~want ~got)
  in
  show ~want:(f Ripe [ TInt I32 ] TUnit) ~got:(f Ripe [ TInt I32 ] TUnit);
  show ~want:(f Ripe [ TInt I32 ] TUnit) ~got:(f C [ TInt I32 ] TUnit);
  show ~want:(f Ripe [ TInt I32 ] TUnit) ~got:(f AbiError [ TInt I32 ] TUnit);
  show ~want:(f Ripe [ TInt I32 ] TUnit) ~got:(f Ripe [] TUnit);
  show ~want:(f Ripe [] (TInt I32)) ~got:(f Ripe [] (TInt I64));
  [%expect
    {|
    Ripe (Int32) -> Unit accepts Ripe (Int32) -> Unit = true
    Ripe (Int32) -> Unit accepts C extern "C" (Int32) -> Unit = false
    Ripe (Int32) -> Unit accepts AbiError extern (Int32) -> Unit = true
    Ripe (Int32) -> Unit accepts Ripe () -> Unit = false
    Ripe () -> Int32 accepts Ripe () -> Int64 = false
    |}]

let%expect_test "typred: an alias is the type behind it" =
  let word = TAlias (keyname 3 "Word", TInt I64) in
  show_compatible ~want:word ~got:(TInt I64);
  show_compatible ~want:(TInt I64) ~got:word;
  show_compatible ~want:word ~got:(TInt I32);
  [%expect
    {|
    Word accepts Int64 = true
    Int64 accepts Word = true
    Word accepts Int32 = false
    |}]

let%expect_test "typred: widening keeps the sign it started with" =
  show_widening ~src:(TInt I8) ~tgt:(TInt I32);
  show_widening ~src:(TInt I32) ~tgt:(TInt I8);
  show_widening ~src:(TInt I32) ~tgt:(TInt I32);
  show_widening ~src:(TInt U8) ~tgt:(TInt U32);
  show_widening ~src:(TInt U8) ~tgt:(TInt I32);
  show_widening ~src:(TInt I8) ~tgt:(TInt U32);
  show_widening ~src:(TFloat F32) ~tgt:(TFloat F64);
  show_widening ~src:(TFloat F64) ~tgt:(TFloat F32);
  show_widening ~src:(TInt I32) ~tgt:(TFloat F64);
  [%expect
    {|
    Int8 widens to Int32 = true
    Int32 widens to Int8 = false
    Int32 widens to Int32 = false
    UInt8 widens to UInt32 = true
    UInt8 widens to Int32 = true
    Int8 widens to UInt32 = false
    Float32 widens to Float64 = true
    Float64 widens to Float32 = false
    Int32 widens to Float64 = false
    |}]

let%expect_test "typred: usize and i64 are the same width so neither widens" =
  show_widening ~src:(TInt I64) ~tgt:(TInt Usize);
  show_widening ~src:(TInt Usize) ~tgt:(TInt I64);
  show_widening ~src:(TInt I32) ~tgt:(TInt Usize);
  show_widening ~src:(TInt U32) ~tgt:(TInt Isize);
  [%expect
    {|
    Int64 widens to USize = false
    USize widens to Int64 = false
    Int32 widens to USize = false
    UInt32 widens to ISize = true
    |}]

let%expect_test "typred: a mixed sign pair climbs to the next signed width" =
  let show a b =
    Printf.printf "%s with %s = %s\n" (show_ty a) (show_ty b)
      (match Typred.common_numeric_ty a b with
      | Some t -> show_ty t
      | None -> "none")
  in
  show (TInt I32) (TInt I32);
  show (TInt I8) (TInt I32);
  show (TInt U8) (TInt I8);
  show (TInt U32) (TInt I32);
  show (TInt U64) (TInt I32);
  show (TInt I64) (TInt U64);
  show (TFloat F32) (TFloat F64);
  show (TInt I32) (TFloat F32);
  [%expect
    {|
    Int32 with Int32 = Int32
    Int8 with Int32 = Int32
    UInt8 with Int8 = Int16
    UInt32 with Int32 = Int64
    UInt64 with Int32 = none
    Int64 with UInt64 = none
    Float32 with Float64 = Float64
    Int32 with Float32 = none
    |}]

let%expect_test "typred: only a bool casts to a bool" =
  show_cast ~src:TBool ~tgt:TBool;
  show_cast ~src:(TInt I32) ~tgt:TBool;
  show_cast ~src:TBool ~tgt:(TInt I32);
  [%expect
    {|
    Bool casts to Bool = true
    Int32 casts to Bool = false
    Bool casts to Int32 = true
    |}]

let%expect_test "typred: a char only crosses to an integer" =
  show_cast ~src:TChar ~tgt:TChar;
  show_cast ~src:TChar ~tgt:(TInt I32);
  show_cast ~src:(TInt I32) ~tgt:TChar;
  show_cast ~src:TChar ~tgt:(TFloat F64);
  [%expect
    {|
    Char casts to Char = true
    Char casts to Int32 = true
    Int32 casts to Char = true
    Char casts to Float64 = false
    |}]

let%expect_test "typred: a number crosses between ints and floats" =
  show_cast ~src:(TInt I32) ~tgt:(TFloat F64);
  show_cast ~src:(TFloat F64) ~tgt:(TInt I64);
  [%expect
    {|
    Int32 casts to Float64 = true
    Float64 casts to Int64 = true
    |}]

let%expect_test "typred: an aggregate only casts to itself" =
  show_cast ~src:point ~tgt:point;
  show_cast ~src:point ~tgt:other;
  show_cast ~src:(TInt I32) ~tgt:(TArray (TError, 2));
  [%expect
    {|
    Point casts to Point = true
    Point casts to Other = false
    Int32 casts to Array(<unknown type>, 2) = true
    |}]

let%expect_test "typred: arithmetic takes numbers and bit work takes integers" =
  show_binop Ast.Add "add";
  show_binop Ast.Mod "mod";
  show_binop Ast.BitAnd "bitand";
  [%expect
    {|
    add Int32 = true
    add Float64 = true
    add Bool = false
    add Char = false
    add String = false
    add Point = false
    add Unit = false

    mod Int32 = true
    mod Float64 = false
    mod Bool = false
    mod Char = false
    mod String = false
    mod Point = false
    mod Unit = false

    bitand Int32 = true
    bitand Float64 = false
    bitand Bool = false
    bitand Char = false
    bitand String = false
    bitand Point = false
    bitand Unit = false
    |}]

let%expect_test "typred: equality reaches further than ordering" =
  show_binop Ast.Eq "eq";
  show_binop Ast.Lt "lt";
  show_binop Ast.And "and";
  [%expect
    {|
    eq Int32 = true
    eq Float64 = true
    eq Bool = true
    eq Char = true
    eq String = false
    eq Point = true
    eq Unit = false

    lt Int32 = true
    lt Float64 = true
    lt Bool = false
    lt Char = true
    lt String = false
    lt Point = false
    lt Unit = false

    and Int32 = false
    and Float64 = false
    and Bool = true
    and Char = false
    and String = false
    and Point = false
    and Unit = false
    |}]

let%expect_test "typred: negation takes numbers and bitnot takes integers" =
  let tys = [ TInt I32; TFloat F64; TBool; TChar ] in
  let show op name =
    List.iter
      (fun ty -> print_unary_pred name ty (Typred.unop_accepts op ty))
      tys;
    print_newline ()
  in
  show Ast.Neg "neg";
  show Ast.BitNot "bitnot";
  show Ast.Not "not";
  [%expect
    {|
    neg Int32 = true
    neg Float64 = true
    neg Bool = false
    neg Char = false

    bitnot Int32 = true
    bitnot Float64 = false
    bitnot Bool = false
    bitnot Char = false

    not Int32 = true
    not Float64 = true
    not Bool = true
    not Char = true
    |}]

let%expect_test "typred: an unknown suffix falls back to the default kind" =
  let show s =
    Printf.printf "%s -> %s %s\n" s
      (show_int_kind (Typred.suffix_kind s))
      (show_float_kind (Typred.float_suffix_kind s))
  in
  show "Int8";
  show "UInt64";
  show "USize";
  show "Float32";
  show "";
  show "nonsense";
  [%expect
    {|
    Int8 -> I8 F64
    UInt64 -> U64 F64
    USize -> Usize F64
    Float32 -> I32 F32
     -> I32 F64
    nonsense -> I32 F64
    |}]

let%expect_test "typred: only integers and errors count as integer" =
  let show ty = print_unary_pred "integer" ty (Typred.is_integer ty) in
  show (TInt I8);
  show (TInt Usize);
  show TError;
  show (TFloat F32);
  show TBool;
  show TChar;
  show (TAlias (keyname 4 "Word", TInt I64));
  [%expect
    {|
    integer Int8 = true
    integer USize = true
    integer <unknown type> = true
    integer Float32 = false
    integer Bool = false
    integer Char = false
    integer Word = true
    |}]

let%expect_test "typred: a signed literal is still a literal" =
  let show src =
    let wrapped = "_f = fn() { return " ^ src ^ " };" in
    match Pipeline.only_func_body wrapped with
    | Some [ { edesc = Return (Some e); _ } ] ->
        Printf.printf "%s = %b\n" src (Typred.is_num_lit e)
    | _ -> print_endline "<unexpected shape>"
  in
  show "1";
  show "1.5";
  show "-1";
  show "- -1";
  show "x";
  show "1 + 1";
  show "true";
  [%expect
    {|
    1 = true
    1.5 = true
    -1 = true
    - -1 = true
    x = false
    1 + 1 = false
    true = false
    |}]

let%expect_test "typred: a place is whatever can be written through" =
  let v = binding "v" point in
  place "a binding" v;
  place "a field" (field v 0 (TInt I32));
  place "an element" (index (binding "a" (TArray (TInt I32, 2))) (TInt I32));
  place "a literal" (Tast.mk Span.dummy (TInt I32) (Tast.TIntLit 1L));
  [%expect
    {|
    a binding lvalue true root v (Point)
    a field lvalue true root v (Point)
    an element lvalue true root a (Array(Int32, 2))
    a literal lvalue false root none (none)
    |}]

let%expect_test "typred: a nested field roots at its binding" =
  let v = binding "v" point in
  place "a nested field" (field (field v 0 point) 1 (TInt I32));
  [%expect {|
    a nested field lvalue true root v (Point)
    |}]
