(* SPDX-License-Identifier: Apache-2.0 *)

open Ripe
open Types
open Fake

let point = struct_ty 1 "Point"
let word = alias_ty 2 "Word" (TInt I64)

let%expect_test "types: a type prints the way it is written" =
  let show t = print_endline (show_ty t) in
  show (TInt U8);
  show (TFloat F32);
  show (TArray (TArray (TChar, 2), 3));
  show point;
  show word;
  show (func_ty [ TInt I32; TStr ] TBool Ripe Fixed);
  show (func_ty [] TUnit C Fixed);
  show TError;
  show TNever;
  show (func_ty [ TCStr ] (TInt I32) C Variadic);
  show (func_ty [] TUnit C Variadic);
  [%expect
    {|
    UInt8
    Float32
    Array(Array(Char, 2), 3)
    Point
    Word
    (Int32, String) -> Bool
    extern "C" () -> Unit
    <unknown type>
    Never
    extern "C" (CString, ..) -> Int32
    extern "C" (..) -> Unit
    |}]

let%expect_test "types: resolving walks down a chain of aliases" =
  let deep = TAlias (keyname 4 "Outer", word) in
  print_endline (show_ty (resolve_ty deep));
  print_endline (show_ty (resolve_ty (TInt I8)));
  [%expect {|
    Int64
    Int8
    |}]

let%expect_test "types: an alias equals the type behind it" =
  let show a b = print_binary_pred "equals" a b (ty_equal a b) in
  show word (TInt I64);
  show word (TInt I32);
  show TError (TInt I32);
  show (TInt I32) TError;
  show (TArray (TError, 2)) (TInt I32);
  show point (TAdt (keyname 1 "Point", []));
  show (TArray (word, 2)) (TArray (TInt I64, 2));
  show (TArray (word, 2)) (TArray (TInt I64, 3));
  show
    (func_ty [ word ] word Ripe Fixed)
    (func_ty [ TInt I64 ] (TInt I64) Ripe Fixed);
  show
    (TAdt (keyname 1 "Point", [ word ]))
    (TAdt (keyname 1 "Point", [ TInt I64 ]));
  [%expect
    {|
    Word equals Int64 = true
    Word equals Int32 = false
    <unknown type> equals Int32 = true
    Int32 equals <unknown type> = true
    Array(<unknown type>, 2) equals Int32 = true
    Point equals Point = true
    Array(Word, 2) equals Array(Int64, 2) = true
    Array(Word, 2) equals Array(Int64, 3) = false
    (Word) -> Word equals (Int64) -> Int64 = true
    Point[Word] equals Point[Int64] = true
    |}]

let%expect_test "types: an error anywhere inside makes the type an error" =
  let show ty = print_unary_pred "has_error" ty (has_error ty) in
  show TError;
  show (TArray (TError, 2));
  show (TAlias (keyname 5 "Bad", TError));
  show (func_ty [ TInt I32 ] TError Ripe Fixed);
  show (func_ty [ TError ] TUnit Ripe Fixed);
  show (TAdt (keyname 1 "Point", [ TError ]));
  show (TArray (TInt I32, 2));
  [%expect
    {|
    has_error <unknown type> = true
    has_error Array(<unknown type>, 2) = true
    has_error Bad = true
    has_error (Int32) -> <unknown type> = true
    has_error (<unknown type>) -> Unit = true
    has_error Point[<unknown type>] = true
    has_error Array(Int32, 2) = false
    |}]

let%expect_test "types: only some kinds are unsigned or float" =
  let tys = [ TInt I32; TInt U32; TInt Isize; TInt Usize; TFloat F64; word ] in
  List.iter (fun ty -> print_unary_pred "unsigned" ty (is_unsigned ty)) tys;
  List.iter (fun ty -> print_unary_pred "float" ty (is_float ty)) tys;
  [%expect
    {|
    unsigned Int32 = false
    unsigned UInt32 = true
    unsigned ISize = false
    unsigned USize = true
    unsigned Float64 = false
    unsigned Word = false
    float Int32 = false
    float UInt32 = false
    float ISize = false
    float USize = false
    float Float64 = true
    float Word = false
    |}]

let%expect_test "types: a wide value takes the full eight bytes" =
  let tys =
    [
      TInt I32;
      TInt I64;
      TInt Usize;
      TInt U32;
      TCStr;
      func_ty [] TUnit Ripe Fixed;
      TFloat F64;
      word;
    ]
  in
  List.iter (fun ty -> print_unary_pred "wide" ty (is_wide ty)) tys;
  [%expect
    {|
    wide Int32 = false
    wide Int64 = true
    wide USize = true
    wide UInt32 = false
    wide CString = true
    wide () -> Unit = true
    wide Float64 = false
    wide Word = true
    |}]

let%expect_test "types: a narrow signed divide needs the overflow check" =
  let tys =
    [ TInt I8; TInt I16; TInt I32; TInt I64; TInt Isize; TInt U32; TInt U64 ]
  in
  List.iter
    (fun ty -> print_unary_pred "checked divide" ty (div_int_needs_check ty))
    tys;
  [%expect
    {|
    checked divide Int8 = false
    checked divide Int16 = false
    checked divide Int32 = true
    checked divide Int64 = true
    checked divide ISize = true
    checked divide UInt32 = false
    checked divide UInt64 = false
    |}]

let%expect_test "types: every integer kind reports its byte size" =
  let show k =
    Printf.printf "%s %d unsigned %b\n" (show_int_kind k) (int_kind_size k)
      (int_kind_is_unsigned k)
  in
  List.iter show int_kinds;
  [%expect
    {|
    Integer 8 unsigned false
    I8 1 unsigned false
    I16 2 unsigned false
    I32 4 unsigned false
    I64 8 unsigned false
    U8 1 unsigned true
    U16 2 unsigned true
    U32 4 unsigned true
    U64 8 unsigned true
    Isize 8 unsigned false
    Usize 8 unsigned true
    |}]

let%expect_test "types: a kind is limited by what it can hold" =
  let show k =
    Printf.printf "%s pos %Ld neg %Ld\n" (show_int_kind k)
      (int_kind_pos_limit k) (int_kind_neg_limit k)
  in
  List.iter show int_kinds;
  [%expect
    {|
    Integer pos 9223372036854775807 neg -9223372036854775808
    I8 pos 127 neg 128
    I16 pos 32767 neg 32768
    I32 pos 2147483647 neg 2147483648
    I64 pos 9223372036854775807 neg -9223372036854775808
    U8 pos 255 neg 0
    U16 pos 65535 neg 0
    U32 pos 4294967295 neg 0
    U64 pos -1 neg 0
    Isize pos 9223372036854775807 neg -9223372036854775808
    Usize pos -1 neg 0
    |}]

let%expect_test "types: a float counts exactly up to its mantissa" =
  List.iter
    (fun k ->
      Printf.printf "%s %Ld size %d\n" (show_float_kind k)
        (float_kind_exact_limit k) (float_kind_size k))
    float_kinds;
  [%expect {|
    F32 16777216 size 4
    F64 9007199254740992 size 8
    |}]

let%expect_test "types: a name maps back to the kind it spells" =
  let show s =
    Printf.printf "%s int %s float %s\n" s
      (match int_kind_of_string s with
      | Some k -> show_int_kind k
      | None -> "none")
      (match float_kind_of_string s with
      | Some k -> show_float_kind k
      | None -> "none")
  in
  show "Int8";
  show "USize";
  show "Float32";
  show "Bool";
  show "I32";
  [%expect
    {|
    Int8 int I8 float none
    USize int Usize float none
    Float32 int none float F32
    Bool int none float none
    I32 int none float none
    |}]

let%expect_test "types: the builtin table covers every spelled out type" =
  let show (name, b) =
    let shown =
      match b with
      | Some t -> show_ty t
      | None -> show_ty (TArray (TInt I32, 3))
    in
    Printf.printf "%s %s\n" name shown
  in
  List.iter show builtins;
  [%expect
    {|
    Int Int
    Int8 Int8
    Int16 Int16
    Int32 Int32
    Int64 Int64
    UInt8 UInt8
    UInt16 UInt16
    UInt32 UInt32
    UInt64 UInt64
    ISize ISize
    USize USize
    Float32 Float32
    Float64 Float64
    Bool Bool
    Char Char
    CString CString
    String String
    Never Never
    Type Type
    Array Array(Int32, 3)
    Unit Unit
    |}]

let%expect_test "types: only the two named abis parse" =
  let show s =
    Printf.printf "%s -> %s\n" s
      (match func_abi_of_string s with
      | Some abi -> show_func_abi abi
      | None -> "none")
  in
  show "Ripe";
  show "C";
  show "ripe";
  show "Rust";
  [%expect
    {|
    Ripe -> Ripe
    C -> C
    ripe -> none
    Rust -> none
    |}]
