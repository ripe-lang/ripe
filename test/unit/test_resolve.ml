(* SPDX-License-Identifier: Apache-2.0 *)

open Spanutils
open Pipeline

let decl_name_span (Ripe.Ast.Bind b) = (Ripe.Resolve.item_name b, b.bind_span)

let%expect_test "resolve: global and function collide" =
  run_src {|
x : Int32 = 1;
x = fn() -> Int32 { return 0 };
|};
  [%expect
    {|
    error: already defined
      at <test>:3:1
        x = fn() -> Int32 { return 0 };
        ^
      at <test>:2:1
        x : Int32 = 1;
        ^ previous definition here
    |}]

let%expect_test "resolve: collision reported in either order" =
  run_src {|
x = fn() -> Int32 { return 0 };
x : Int32 = 1;
|};
  [%expect
    {|
    error: already defined
      at <test>:3:1
        x : Int32 = 1;
        ^
      at <test>:2:1
        x = fn() -> Int32 { return 0 };
        ^ previous definition here
    |}]

let%expect_test "resolve: duplicate function same signature" =
  run_src {|
f = fn() -> Unit {};
f = fn() -> Unit {};
|};
  [%expect
    {|
    error: already defined
      at <test>:3:1
        f = fn() -> Unit {};
        ^
      at <test>:2:1
        f = fn() -> Unit {};
        ^ previous definition here
    |}]

let%expect_test "resolve: duplicate function different signature" =
  run_src
    {|
f = fn() -> Int32 { return 0 };
f = fn(a: Int32) -> Int32 { return a };
|};
  [%expect
    {|
    error: already defined
      at <test>:3:1
        f = fn(a: Int32) -> Int32 { return a };
        ^
      at <test>:2:1
        f = fn() -> Int32 { return 0 };
        ^ previous definition here
    |}]

let%expect_test "resolve: nested block shadow does not leak" =
  run_src
    {|
main = fn() -> Int32 {
  x : Int32 = 1;
  { x : Int32 = 2; _ = x };
  return x
};
|};
  [%expect {| ok |}]

let%expect_test "resolve: same scope redeclare is an error" =
  run_src
    {|
main = fn() -> Int32 {
  x : Int32 = 1;
  x : Int32 = x + 4;
  return x
};
|};
  [%expect
    {|
    error: already defined
      at <test>:4:3
          x : Int32 = x + 4;
          ^
      at <test>:3:3
          x : Int32 = 1;
          ^ previous definition here
    |}]

let%expect_test "resolve: loop variable is scoped to the loop" =
  run_src
    {|
main = fn() -> Int32 {
  i : Int32 = 99;
  for i = 0..3 { };
  return i
};
|};
  [%expect {| ok |}]

let%expect_test "resolve: = on a function name declares a local" =
  run_src
    {|
g = fn() -> Unit {};
main = fn() -> Int32 {
  g = g;
  _ = g;
  return 0
};
|};
  [%expect {| ok |}]

let%expect_test "resolve: a binding shadowing a global is assignable" =
  run_src
    {|
C : Int32 = 5;
main = fn() -> Int32 {
  C : Int32 = 1;
  C = 2;
  return C
};
|};
  [%expect {| ok |}]

let%expect_test "resolve: duplicate parameter names" =
  run_src {|
f = fn(a: Int32, a: Int32) -> Int32 { return a };
|};
  [%expect
    {|
    error: already defined
      at <test>:2:18
        f = fn(a: Int32, a: Int32) -> Int32 { return a };
                         ^~~~~~~~
      at <test>:2:8
        f = fn(a: Int32, a: Int32) -> Int32 { return a };
               ^~~~~~~~ previous definition here
    |}]

let%expect_test "resolve: function called before its definition" =
  run_src
    {|
main = fn() -> Int32 { return g() };
g = fn() -> Int32 { return 7 };
|};
  [%expect {| ok |}]

let%expect_test "resolve: poison variable lets type checking continue" =
  run_src
    {|f = fn() -> Int32 { return missing };
g = fn() -> Int32 { return true };|};
  [%expect
    {|
    error: undefined variable
      at <test>:1:28
        f = fn() -> Int32 { return missing };
                                   ^~~~~~~
    error: type mismatch
      at <test>:2:28
        g = fn() -> Int32 { return true };
                                   ^~~~ expected Int32, found Bool
    |}]

let%expect_test "resolve: poison type lets type checking continue" =
  run_src {|f = fn(x: Missing) -> Unit {};
g = fn() -> Int32 { return true };|};
  [%expect
    {|
    error: undefined type
      at <test>:1:11
        f = fn(x: Missing) -> Unit {};
                  ^~~~~~~
    error: type mismatch
      at <test>:2:28
        g = fn() -> Int32 { return true };
                                   ^~~~ expected Int32, found Bool
    |}]

let%expect_test "resolve: shadow inside if body does not leak" =
  run_src
    {|
main = fn() -> Int32 {
  x : Int32 = 1;
  if x > 0 {
    x : Int32 = 2;
    x = x + 1
  };
  return x
};
|};
  [%expect {| ok |}]

let%expect_test "resolve: shadow inside while body does not leak" =
  run_src
    {|
main = fn() -> Int32 {
  x : Int32 = 0;
  while x < 3 {
    y : Int32 = x;
    x = y + 1
  };
  return x
};
|};
  [%expect {| ok |}]

let%expect_test "resolve: local inside for body does not leak" =
  run_src
    {|
main = fn() -> Int {
  sum : Int = 0;
  for i = 0..3 {
    t : Int = i;
    sum = sum + t
  };
  return sum
};
|};
  [%expect {| ok |}]

let%expect_test "resolve: loop variable is not visible after the loop" =
  run_src
    {|
main = fn() -> Int {
  s : Int = 0;
  for i = 0..3 { s = s + i };
  return i
};
|};
  [%expect
    {|
    error: undefined variable
      at <test>:5:10
          return i
                 ^
    |}]

let%expect_test "resolve: extern and function names coexist" =
  run_src
    {|
puts : (CString) -> Int32 = extern "C";
main = fn() -> Int32 { return 0 };
|};
  [%expect {| ok |}]

let%expect_test "resolve: same local name in two functions" =
  run_src
    {|
a = fn() -> Int32 {
  x : Int32 = 1;
  return x
};
b = fn() -> Int32 {
  x : Int32 = 2;
  return x
};
main = fn() -> Int32 { return a() + b() };
|};
  [%expect {| ok |}]

let%expect_test "resolve: call to an undefined function" =
  run_src {|
main = fn() -> Int32 { return nope() };
|};
  [%expect
    {|
    error: undefined function
      at <test>:2:31
        main = fn() -> Int32 { return nope() };
                                      ^~~~
    |}]

let%expect_test "resolve: global is visible in a function" =
  run_src {|
C : Int32 = 5;
main = fn() -> Int32 { return C };
|};
  [%expect {| ok |}]

let%expect_test "resolve: nested block reads the enclosing param" =
  run_src
    {|
f = fn(a: Int32) -> Int32 {
  {
    a : Int32 = a + 1;
    return a
  }
};
main = fn() -> Int32 { return f(1) };
|};
  [%expect {| ok |}]

let%expect_test "resolve: a local function may call a later sibling" =
  run_src
    {|f = fn() -> Int32 {
  first = fn(x: Int32) -> Int32 { second(x) };
  second = fn(x: Int32) -> Int32 { x + 1 };
  first(4)
};|};
  [%expect {| ok |}]

let%expect_test "resolve: a local function cannot capture a variable" =
  run_src
    {|f = fn() -> Int32 {
  x = 4;
  read = fn() -> Int32 { x };
  read()
};|};
  [%expect
    {|
    error: cannot capture variable
      at <test>:3:26
          read = fn() -> Int32 { x };
                                 ^
    |}]

let%expect_test "resolve: a local declaration stays in its block" =
  run_src {|f = fn() -> Unit {
  { Coord = Int32 };
  x : Coord = 1
  _ = x
};|};
  [%expect
    {|
    error: undefined type
      at <test>:3:7
          x : Coord = 1
              ^~~~~
    |}]

let%expect_test "resolve: a captured variable shadows a module function" =
  run_src
    {|x = fn() -> Int32 { 7 };
outer = fn() -> Int32 {
  x = 1;
  inner = fn() -> Int32 { x() };
  inner()
};|};
  [%expect
    {|
    error: cannot capture variable
      at <test>:4:27
          inner = fn() -> Int32 { x() };
                                  ^
    |}]

let%expect_test "resolve: a span with no symbol comes back empty" =
  let src = {|target = fn() -> Int32 { return 1 };|} in
  let decls, uses = resolve_src src in
  let _, recorded = decl_name_span (List.hd decls) in
  let show what sp =
    Printf.printf "%s %s\n" what
      (match Ripe.Resolve.sym_at_opt uses sp with
      | Some s -> s.Ripe.Symbol.name
      | None -> "none")
  in
  show "the declaration" recorded;
  show "just the name" (span src "target");
  show "a literal" (span src "1");
  show "nothing" Ripe.Span.dummy;
  [%expect
    {|
    the declaration target
    just the name none
    a literal none
    nothing none
    |}]

let%expect_test "resolve: a symbol keeps its key and source name" =
  let src = {|target = fn() -> Int32 { return 1 };|} in
  let decls, uses = resolve_src src in
  let _, recorded = decl_name_span (List.hd decls) in
  let sym = Ripe.Resolve.sym_at uses recorded in
  let keyname = Ripe.Resolve.keyname_of sym in
  Printf.printf "%s key matches %b\n"
    (Ripe.Keyname.show keyname)
    (Ripe.Keyname.key keyname = Ripe.Symbol.key sym);
  [%expect {| target key matches true |}]

let%expect_test "resolve: a function declared in a body is lifted out" =
  let src =
    {|outer = fn() -> Int32 {
  inner = fn() -> Int32 { return 1 };
  return inner()
};|}
  in
  let decls, uses = resolve_src src in
  let name decl =
    let n, _ = decl_name_span decl in
    Ripe.Interner.text n.value
  in
  Printf.printf "top %s\n" (String.concat " " (List.map name decls));
  Printf.printf "lifted %s\n"
    (String.concat " " (List.map name (Ripe.Resolve.local_decls uses)));
  [%expect {|
    top outer
    lifted inner
    |}]

let%expect_test "resolve: nothing is lifted when no body declares one" =
  let _, uses = resolve_src {|target = fn() -> Int32 { return 1 };|} in
  Printf.printf "%d\n" (List.length (Ripe.Resolve.local_decls uses));
  [%expect {| 0 |}]

let%expect_test "resolve: the builtin types are all in scope" =
  let _, uses = resolve_src {|f = fn() -> Int32 { return 1 };|} in
  let builtins = Ripe.Resolve.builtins uses in
  let name (_, b) =
    match b with Some t -> Ripe.Types.show_ty t | None -> "Array"
  in
  print_endline (String.concat " " (List.map name builtins));
  Printf.printf "%d\n" (List.length builtins);
  [%expect
    {|
    Int Int8 Int16 Int32 Int64 UInt8 UInt16 UInt32 UInt64 ISize USize Float32 Float64 Bool Char CString String Never Type Array Unit
    21
    |}]

let%expect_test "resolve: the dump lists what each name resolved to" =
  let _, uses = resolve_src {|f = fn(a: Int32) -> Int32 { return a };|} in
  print_string (Ripe.Resolve.dump uses);
  [%expect
    {|
    Resolver output

    Each line maps a source byte range to its definition.
    * (start,end): source byte range
    * #id: declaration ID
    * #-id: built in declaration
    * kind name: resolved definition

    (0,38) -> #0 Func f
    (7,15) -> #1 Param a
    (10,15) -> #-5 Type Int32
    (20,25) -> #-5 Type Int32
    (35,36) -> #1 Param a
    |}]

let%expect_test "resolve: a param, for var or match binding can't be captured" =
  run_src
    {|take = fn(a: Int32) -> Unit {
  f = fn() -> Int32 { a };
  _ = f
};
walk = fn(xs: Array(Int32, 2)) -> Unit {
  for v = xs {
    g = fn() -> Int32 { v };
    _ = g
  }
};
pick = fn(n: Int32) -> Unit {
  match n {
    m => {
      h = fn() -> Int32 { m };
      _ = h
    },
  }
};|};
  [%expect
    {|
    error: cannot capture variable
      at <test>:2:23
          f = fn() -> Int32 { a };
                              ^
    error: cannot capture variable
      at <test>:7:25
            g = fn() -> Int32 { v };
                                ^
    error: cannot capture variable
      at <test>:14:27
              h = fn() -> Int32 { m };
                                  ^
    |}]
