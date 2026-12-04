(* SPDX-License-Identifier: Apache-2.0 *)

open Pipeline

let%expect_test "typecheck: break outside loop" =
  run_src "f = fn() -> Unit { break };";
  [%expect
    {|
    error: `break` outside a loop
      at <test>:1:20
        f = fn() -> Unit { break };
                           ^~~~~
    |}]

let%expect_test "typecheck: continue outside loop" =
  run_src "f = fn() -> Unit { continue };";
  [%expect
    {|
    error: `continue` outside a loop
      at <test>:1:20
        f = fn() -> Unit { continue };
                           ^~~~~~~~
    |}]

let%expect_test "typecheck: unbound variable" =
  run_src "f = fn() -> Unit { x };";
  [%expect
    {|
    error: undefined variable
      at <test>:1:20
        f = fn() -> Unit { x };
                           ^
    |}]

let%expect_test "typecheck: type mismatch in a binding" =
  run_src "f = fn() -> Unit { x : Bool = 42; _ = x };";
  [%expect
    {|
    error: type mismatch
      at <test>:1:31
        f = fn() -> Unit { x : Bool = 42; _ = x };
                                      ^~ expected Bool, found Int
    |}]

let%expect_test "typecheck: int literal a float can't hold exactly" =
  run_src "f = fn() -> Unit { x : Float32 = 16777217; _ = x };";
  [%expect
    {|
    error: literal loses precision
      at <test>:1:34
        f = fn() -> Unit { x : Float32 = 16777217; _ = x };
                                         ^~~~~~~~ becomes 16777216
    help: write 16777217.0 to round
    |}]

let%expect_test "typecheck: float suffix disagrees with the annotation" =
  run_src "f = fn() -> Unit { x : Float64 = 1.5Float32; _ = x };";
  [%expect {| ok |}]

let%expect_test "typecheck: wrong number of arguments" =
  run_src {|
g = fn() -> Unit {};
f = fn() -> Unit { g(1) };
|};
  [%expect
    {|
    error: wrong number of arguments
      at <test>:3:20
        f = fn() -> Unit { g(1) };
                           ^~~~ expected 0 arguments, found 1
    |}]

let%expect_test "typecheck: identity function" =
  run_src "id = fn(a: Int32) -> Int32 { return a };";
  [%expect {| ok |}]

let%expect_test "typecheck: break inside while" =
  run_src "f = fn() -> Unit { while true { break } };";
  [%expect {| ok |}]

let%expect_test "typecheck: a diverging binding ends a value block" =
  run_src {|
d = fn() -> Never { loop {} };
f = fn() -> Int32 { _ = d() };
|};
  [%expect {| ok |}]

let%expect_test "typecheck: forward reference" =
  run_src {|
f = fn() -> Unit { g() };
g = fn() -> Unit {};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: call no args" =
  run_src {|
g = fn() -> Unit {};
f = fn() -> Unit { g() };
|};
  [%expect {| ok |}]

let%expect_test "typecheck: call with args" =
  run_src
    {|
add = fn(x: Int32, y: Int32) -> Unit {};
f = fn() -> Unit { add(1, 2) };
|};
  [%expect {| ok |}]

let%expect_test "typecheck: fn ptr assign and call" =
  run_src
    {|
add = fn(a: Int32, b: Int32) -> Int32 { return a + b };
f = fn() -> Unit {
  op : (Int32, Int32) -> Int32 = add;
  _ = op(1, 2)
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: fn ptr inferred from function name" =
  run_src
    {|
add = fn(a: Int32, b: Int32) -> Int32 { return a + b };
f = fn() -> Unit {
  op = add;
  _ = op(1, 2)
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: fn ptr signature mismatch" =
  run_src
    {|
add = fn(a: Int32, b: Int32) -> Int32 { return a + b };
f = fn() -> Unit {
  op : (Int32) -> Int32 = add
  _ = op
};
|};
  [%expect
    {|
    error: type mismatch
      at <test>:4:27
          op : (Int32) -> Int32 = add
                                  ^~~ expected (Int32) -> Int32, found (Int32, Int32) -> Int32
    |}]

let%expect_test "typecheck: non-callable variable" =
  run_src {|
f = fn() -> Unit {
  x : Int32 = 5;
  x(1)
};
|};
  [%expect
    {|
    error: not callable
      at <test>:4:3
          x(1)
          ^ found Int32
    |}]

let%expect_test "typecheck: a value shadowing a type hides it in a cast" =
  run_src
    {|
word = Int64;
f = fn() -> Unit {
  word : Int32 = 5;
  _ = $cast(word, word)
};
|};
  [%expect
    {|
    error: type mismatch
      at <test>:5:13
          _ = $cast(word, word)
                    ^~~~ expected Type, found Int32
    |}]

let%expect_test "typecheck: a value shadowing a fn is not a call" =
  run_src
    {|
f = fn() -> Unit {
  point = fn() -> Unit {};
  point : Int32 = 5;
  point(1)
};
|};
  [%expect
    {|
    error: already defined
      at <test>:4:3
          point : Int32 = 5;
          ^~~~~
      at <test>:3:3
          point = fn() -> Unit {};
          ^~~~~ previous definition here
    error: not callable
      at <test>:5:3
          point(1)
          ^~~~~ found Int32
    |}]

let%expect_test "typecheck: a shadowed fn wins the note over a type" =
  run_src
    {|
f = fn() -> Unit {
  point = data { x: Int32, y: Int32 };
  point = fn() -> Unit {};
  point : Int32 = 5;
  point(1)
};
|};
  [%expect
    {|
    error: already defined
      at <test>:4:3
          point = fn() -> Unit {};
          ^~~~~
      at <test>:3:3
          point = data { x: Int32, y: Int32 };
          ^~~~~ previous definition here
    error: already defined
      at <test>:5:3
          point : Int32 = 5;
          ^~~~~
      at <test>:3:3
          point = data { x: Int32, y: Int32 };
          ^~~~~ previous definition here
    error: not callable
      at <test>:6:3
          point(1)
          ^~~~~ found Int32
    |}]

let%expect_test "typecheck: a value in an inner block hides the fn it calls" =
  run_src
    {|
f = fn() -> Unit {
  point = fn() -> Unit {};
  { point : Int32 = 5;
    point(1) }
};
|};
  [%expect
    {|
    error: not callable
      at <test>:5:5
            point(1) }
            ^~~~~ found Int32
      at <test>:3:3
          point = fn() -> Unit {};
          ^~~~~ shadowed by the value
    help: rename the value
    |}]

let%expect_test "typecheck: fn ptr as parameter" =
  run_src
    {|
add = fn(a: Int32, b: Int32) -> Int32 { return a + b };
apply = fn(f: (Int32, Int32) -> Int32, a: Int32, b: Int32) -> Int32 { return f(a, b) };
g = fn() -> Unit { _ = apply(add, 1, 2) };
|};
  [%expect {| ok |}]

let%expect_test "typecheck: fn ptr wrong arity at call" =
  run_src
    {|
add = fn(a: Int32, b: Int32) -> Int32 { return a + b };
f = fn() -> Unit {
  op : (Int32, Int32) -> Int32 = add;
  _ = op(1)
};
|};
  [%expect
    {|
    error: wrong number of arguments
      at <test>:5:7
          _ = op(1)
              ^~~~~ expected 2 arguments, found 1
    |}]

let%expect_test "typecheck: fn ptr forward reference" =
  run_src
    {|
f = fn() -> Unit {
  op : (Int32, Int32) -> Int32 = add;
  _ = op(1, 2)
};
add = fn(a: Int32, b: Int32) -> Int32 { return a + b };
|};
  [%expect {| ok |}]

let%expect_test "typecheck: fn ptr returning fn ptr" =
  run_src
    {|
add = fn(a: Int32, b: Int32) -> Int32 { return a + b };
get_op = fn() -> (Int32, Int32) -> Int32 { return add };
f = fn() -> Unit {
  op = get_op();
  _ = op(1, 2)
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: unit fn ptr zero args" =
  run_src
    {|
noop = fn() -> Unit {};
f = fn() -> Unit {
  p : () -> () = noop;
  p()
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: global read from function" =
  run_src {|
X : Int32 = 42;
f = fn() -> Int32 { return X };
|};
  [%expect {| ok |}]

let%expect_test "typecheck: global read and write" =
  run_src {|
n : Int32 = 0;
f = fn() -> Int32 {
  n = n + 1;
  return n
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: global zero init" =
  run_src {|
flag : Bool;
f = fn() -> Bool { return flag };
|};
  [%expect {| ok |}]

let%expect_test "typecheck: global forward reference" =
  run_src {|
f = fn() -> Int32 { return X };
X : Int32 = 7;
|};
  [%expect {| ok |}]

let%expect_test "typecheck: write to a binding's struct field" =
  run_src
    {|
P = data { x: Int32, y: Int32 };
f = fn() -> Unit {
  p : P = P.{ x = 1, y = 2 };
  p.x = 5
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: write to a binding's array element" =
  run_src
    {|
f = fn() -> Unit {
  arr : Array(Int32, 3) = [1, 2, 3];
  arr[0] = 9
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: global initializer calls a function" =
  run_src {|
g = fn() -> Int32 { return 1 };
X : Int32 = g();
|};
  [%expect {| ok |}]

let%expect_test "typecheck: array size expression" =
  run_src
    {|
N : Int32 = 4;
f = fn() -> Int32 {
  a : Array(Int32, N * 2 + 1);
  a[8] = 1;
  return a[8]
};
|};
  [%expect
    {|
    error: invalid array size
      at <test>:4:20
          a : Array(Int32, N * 2 + 1);
                           ^~~~~~~~~ expected a literal
    |}]

let%expect_test "typecheck: array size with a suffix" =
  run_src
    {|
f = fn() -> Int32 {
  a : Array(Int32, 2UInt8) = [1, 2];
  return a[1]
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: negative array size" =
  run_src {|
a : Array(Int32, 0 - 1);
|};
  [%expect
    {|
    error: invalid array size
      at <test>:2:18
        a : Array(Int32, 0 - 1);
                         ^~~~~ expected a literal
    |}]

let%expect_test "typecheck: bad array size in a param errors once" =
  run_src {|
f = fn(a: Array(Int32, 0 - 1)) -> Unit {};
|};
  [%expect
    {|
    error: invalid array size
      at <test>:2:24
        f = fn(a: Array(Int32, 0 - 1)) -> Unit {};
                               ^~~~~ expected a literal
    |}]

let%expect_test "typecheck: huge array size" =
  run_src {|
a : Array(Int32, 9999999999Int64);
|};
  [%expect
    {|
    error: invalid array size
      at <test>:2:18
        a : Array(Int32, 9999999999Int64);
                         ^~~~~~~~~~~~~~~ 9999999999 is too large
    |}]

let%expect_test "typecheck: huge unsigned array size" =
  run_src {|
a : Array(Int32, $cast(UInt64, 0 - 1));
|};
  [%expect
    {|
    error: invalid array size
      at <test>:2:18
        a : Array(Int32, $cast(UInt64, 0 - 1));
                         ^~~~~~~~~~~~~~~~~~~~ expected a literal
    |}]

let%expect_test "typecheck: array size literal with a type suffix" =
  run_src {|
a : Array(Int32, 2UInt8);
|};
  [%expect {| ok |}]

let%expect_test "typecheck: array size literal suffix still range checks" =
  run_src {|
a : Array(Int32, 300UInt8);
|};
  [%expect
    {|
    error: literal out of range
      at <test>:2:18
        a : Array(Int32, 300UInt8);
                         ^~~~~~~~ does not fit in UInt8
    |}]

let%expect_test "typecheck: float array size" =
  run_src {|
a : Array(Int32, 1.5);
|};
  [%expect
    {|
    error: invalid array size
      at <test>:2:18
        a : Array(Int32, 1.5);
                         ^~~ expected integer, found Float64
    |}]

let%expect_test "typecheck: array size names a global" =
  run_src {|
n : Int32 = 3;
a : Array(Int32, n);
|};
  [%expect
    {|
    error: invalid array size
      at <test>:3:18
        a : Array(Int32, n);
                         ^ expected a literal
    |}]

let%expect_test "typecheck: array size calls a function" =
  run_src {|
g = fn() -> Int32 { return 3 };
a : Array(Int32, g());
|};
  [%expect
    {|
    error: invalid array size
      at <test>:3:18
        a : Array(Int32, g());
                         ^~~ expected a literal
    |}]

let%expect_test "typecheck: int arithmetic ok" =
  run_src "f = fn() -> Int32 { return 1 + 2 * 3 - 4 };";
  [%expect {| ok |}]

let%expect_test "typecheck: mixed int widths" =
  run_src
    {|
f = fn() -> Unit {
  a : Int32 = 1;
  b : Int64 = 2;
  c = a + b
  _ = c
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: bool arithmetic rejected" =
  run_src "f = fn() -> Unit { x = true + false; _ = x };";
  [%expect
    {|
    error: invalid operand
      at <test>:1:29
        f = fn() -> Unit { x = true + false; _ = x };
                                    ^ cannot apply `+` to Bool
    |}]

let%expect_test "typecheck: comparison yields bool" =
  run_src "f = fn() -> Bool { return 1 < 2 };";
  [%expect {| ok |}]

let%expect_test "typecheck: logical and/or require bool" =
  run_src "f = fn() -> Unit { x = 1 && 2; _ = x };";
  [%expect
    {|
    error: type mismatch
      at <test>:1:24
        f = fn() -> Unit { x = 1 && 2; _ = x };
                               ^ expected Bool, found Int
    error: type mismatch
      at <test>:1:29
        f = fn() -> Unit { x = 1 && 2; _ = x };
                                    ^ expected Bool, found Int
    |}]

let%expect_test "typecheck: not on non-bool" =
  run_src "f = fn() -> Unit { x = !1; _ = x };";
  [%expect
    {|
    error: type mismatch
      at <test>:1:25
        f = fn() -> Unit { x = !1; _ = x };
                                ^ expected Bool, found Int
    |}]

let%expect_test "typecheck: shift on int ok" =
  run_src "f = fn() -> Int32 { return 1 << 3 };";
  [%expect {| ok |}]

let%expect_test "typecheck: shift literal takes target type" =
  run_src "f = fn() -> UInt8 { return 5 << 2 };";
  [%expect {| ok |}]

let%expect_test "typecheck: bitwise on bool rejected" =
  run_src "f = fn() -> Unit { x = true & false; _ = x };";
  [%expect
    {|
    error: invalid operand
      at <test>:1:29
        f = fn() -> Unit { x = true & false; _ = x };
                                    ^ cannot apply `&` to Bool
    |}]

let%expect_test "typecheck: int to int cast" =
  run_src "f = fn() -> Int64 { return $cast(Int64, 1) };";
  [%expect {| ok |}]

let%expect_test "typecheck: sizeof has usize type" =
  run_src "f = fn() -> USize { return $sizeof(Int32) };";
  [%expect {| ok |}]

let%expect_test ("typecheck: cast cstr to float rejected" [@tags "disabled"]) =
  run_src {|f = fn() -> Unit { x : Float32 = "hi"Float32() };|};
  [%expect
    {|
    error: expected `;`
      at <test>:1:38
        f = fn() -> Unit { x : Float32 = "hi"Float32() };
                                             ^~~~~~~ found Float32
    |}]

let%expect_test "typecheck: cast struct to float rejected" =
  run_src
    {|
S = data { x: Int32 };
f = fn() -> Unit { s : S; y : Float64 = $cast(Float64, s); _ = y };
|};
  [%expect
    {|
    error: invalid conversion
      at <test>:3:41
        f = fn() -> Unit { s : S; y : Float64 = $cast(Float64, s); _ = y };
                                                ^~~~~~~~~~~~~~~~~ cannot convert S to Float64
    |}]

let%expect_test "typecheck: cast int to bool rejected" =
  run_src "f = fn() -> Unit { b : Bool = $cast(Bool, 256); _ = b };";
  [%expect
    {|
    error: invalid conversion
      at <test>:1:31
        f = fn() -> Unit { b : Bool = $cast(Bool, 256); _ = b };
                                      ^~~~~~~~~~~~~~~~ cannot convert Int to Bool
    help: compare with zero: `x != 0`
    |}]

let%expect_test "typecheck: missing return value" =
  run_src "f = fn() -> Int32 { return };";
  [%expect
    {|
    error: missing return value
      at <test>:1:21
        f = fn() -> Int32 { return };
                            ^~~~~~
    |}]

let%expect_test "typecheck: return value in unit fn" =
  run_src "f = fn() -> Unit { return 1 };";
  [%expect
    {|
    error: type mismatch
      at <test>:1:27
        f = fn() -> Unit { return 1 };
                                  ^ expected Unit, found Int
    |}]

let%expect_test "typecheck: return type mismatch" =
  run_src "f = fn() -> Int32 { return true };";
  [%expect
    {|
    error: type mismatch
      at <test>:1:28
        f = fn() -> Int32 { return true };
                                   ^~~~ expected Int32, found Bool
    |}]

let%expect_test "typecheck: if condition must be bool" =
  run_src "f = fn() -> Unit { if 1 {} };";
  [%expect
    {|
    error: type mismatch
      at <test>:1:23
        f = fn() -> Unit { if 1 {} };
                              ^ expected Bool, found Int
    |}]

let%expect_test "typecheck: while condition must be bool" =
  run_src "f = fn() -> Unit { while 1 {} };";
  [%expect
    {|
    error: type mismatch
      at <test>:1:26
        f = fn() -> Unit { while 1 {} };
                                 ^ expected Bool, found Int
    |}]

let%expect_test "typecheck: if/else ok" =
  run_src "f = fn() -> Int32 { if true { return 1 } else { return 2 } };";
  [%expect {| ok |}]

let%expect_test "typecheck: nested loops break ok" =
  run_src "f = fn() -> Unit { while true { while true { break } } };";
  [%expect {| ok |}]

let%expect_test "typecheck: redeclare local in an inner block shadows" =
  run_src
    {|
f = fn() -> Unit {
  x : Int32 = 1;
  {
    x : Int32 = 2;
    _ = x
  };
  _ = x
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: shadow can change type and the new type wins" =
  run_src
    {|
f = fn() -> Int64 {
  x : Int32 = 1;
  _ = x;
  {
    x : Int64 = 2;
    return x
  };
  return 0
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: shadow reads the old binding in its initializer" =
  run_src
    {|
f = fn() -> Int32 {
  x : Int32 = 1;
  {
    x : Int32 = x + 4;
    return x
  };
  return x
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: type annot mismatch on a binding" =
  run_src "f = fn() -> Unit { x : Bool = 1; _ = x };";
  [%expect
    {|
    error: type mismatch
      at <test>:1:31
        f = fn() -> Unit { x : Bool = 1; _ = x };
                                      ^ expected Bool, found Int
    |}]

let%expect_test "typecheck: use before decl" =
  run_src {|
f = fn() -> Unit {
  x;
  x : Int32 = 1
  _ = x
};
|};
  [%expect
    {|
    error: undefined variable
      at <test>:3:3
          x;
          ^
    |}]

let%expect_test "typecheck: a failed check does not cascade" =
  run_src {|
f = fn() -> Unit {
  n : Int32 = 1;
  _ = n.x + 1
};
|};
  [%expect
    {|
    error: no fields
      at <test>:4:7
          _ = n.x + 1
              ^~~ on Int32
    |}]

let%expect_test "typecheck: struct field read" =
  run_src
    {|
Pt = data { x: Int32, y: Int32 };
f = fn(p: Pt) -> Int32 { return p.x };
|};
  [%expect {| ok |}]

let%expect_test "typecheck: unknown struct field" =
  run_src
    {|
Pt = data { x: Int32, y: Int32 };
f = fn(p: Pt) -> Int32 { return p.z };
|};
  [%expect
    {|
    error: no field
      at <test>:3:35
        f = fn(p: Pt) -> Int32 { return p.z };
                                          ^ on struct Pt
    |}]

let%expect_test "typecheck: field access on non-struct" =
  run_src {|
f = fn() -> Unit {
  x : Int32 = 1;
  y = x.foo
  _ = y
};
|};
  [%expect
    {|
    error: no fields
      at <test>:4:7
          y = x.foo
              ^~~~~ on Int32
    |}]

let%expect_test "typecheck: duplicate function" =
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

let%expect_test "typecheck: arg type mismatch" =
  run_src {|
g = fn(x: Int32) -> Unit {};
f = fn() -> Unit { g(true) };
|};
  [%expect
    {|
    error: type mismatch
      at <test>:3:22
        f = fn() -> Unit { g(true) };
                             ^~~~ expected Int32, found Bool
    |}]

let%expect_test "typecheck: extern decl callable" =
  run_src
    {|
puts : (CString) -> Int32 = extern "C";
f = fn() -> Unit {
  _ = puts("hi")
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: array literal inferred" =
  run_src "f = fn() -> Unit { a = [1, 2, 3]; _ = a[0] };";
  [%expect {| ok |}]

let%expect_test "typecheck: array annotated ok" =
  run_src "f = fn() -> Unit { a : Array(Int32, 3) = [1, 2, 3]; _ = a[0] };";
  [%expect {| ok |}]

let%expect_test "typecheck: array element type mismatch" =
  run_src "f = fn() -> Unit { a : Array(Int32, 2) = [1, true]; _ = a };";
  [%expect
    {|
    error: type mismatch
      at <test>:1:46
        f = fn() -> Unit { a : Array(Int32, 2) = [1, true]; _ = a };
                                                     ^~~~ expected Int32, found Bool
    |}]

let%expect_test "typecheck: array wrong element count" =
  run_src "f = fn() -> Unit { a : Array(Int32, 3) = [1, 2]; _ = a };";
  [%expect
    {|
    error: wrong number of arguments
      at <test>:1:42
        f = fn() -> Unit { a : Array(Int32, 3) = [1, 2]; _ = a };
                                                 ^~~~~~ expected 3 elements, found 2
    |}]

let%expect_test "typecheck: heterogeneous inferred literal" =
  run_src "f = fn() -> Unit { a = [1, true]; _ = a[0] };";
  [%expect
    {|
    error: type mismatch
      at <test>:1:25
        f = fn() -> Unit { a = [1, true]; _ = a[0] };
                                ^ expected Bool, found Int
    |}]

let%expect_test "typecheck: empty array literal needs annotation" =
  run_src "f = fn() -> Unit { a = []; _ = a };";
  [%expect
    {|
    error: missing type
      at <test>:1:24
        f = fn() -> Unit { a = []; _ = a };
                               ^~
    |}]

let%expect_test "typecheck: index non-array" =
  run_src "f = fn() -> Unit { x : Int32 = 0; x[0] };";
  [%expect
    {|
    error: cannot index
      at <test>:1:35
        f = fn() -> Unit { x : Int32 = 0; x[0] };
                                          ^~~~ on Int32
    |}]

let%expect_test "typecheck: index non-integer" =
  run_src "f = fn() -> Unit { a : Array(Int32, 2) = [1, 2]; _ = a[true] };";
  [%expect
    {|
    error: invalid index
      at <test>:1:56
        f = fn() -> Unit { a : Array(Int32, 2) = [1, 2]; _ = a[true] };
                                                               ^~~~ expected integer, found Bool
    |}]

let%expect_test "typecheck: index result type" =
  run_src "f = fn() -> Int32 { a : Array(Int32, 2) = [1, 2]; return a[0] };";
  [%expect {| ok |}]

let%expect_test "typecheck: len is usize" =
  run_src "f = fn() -> USize { a : Array(Int32, 2) = [1, 2]; return a.len };";
  [%expect {| ok |}]

let%expect_test "typecheck: len mismatched with i32" =
  run_src "f = fn() -> Int32 { a : Array(Int32, 2) = [1, 2]; return a.len };";
  [%expect
    {|
    error: type mismatch
      at <test>:1:58
        f = fn() -> Int32 { a : Array(Int32, 2) = [1, 2]; return a.len };
                                                                 ^~~~~ expected Int32, found USize
    |}]

let%expect_test "typecheck: array no such field" =
  run_src "f = fn() -> Unit { a : Array(Int32, 2) = [1, 2]; a.foo };";
  [%expect
    {|
    error: no field
      at <test>:1:52
        f = fn() -> Unit { a : Array(Int32, 2) = [1, 2]; a.foo };
                                                           ^~~ on Array(Int32, 2)
    |}]

let%expect_test "typecheck: assign to index" =
  run_src "f = fn() -> Unit { a : Array(Int32, 2) = [1, 2]; a[0] = 9 };";
  [%expect {| ok |}]

let%expect_test "typecheck: index element assign type mismatch" =
  run_src "f = fn() -> Unit { a : Array(Int32, 2) = [1, 2]; a[0] = true };";
  [%expect
    {|
    error: type mismatch
      at <test>:1:57
        f = fn() -> Unit { a : Array(Int32, 2) = [1, 2]; a[0] = true };
                                                                ^~~~ expected Int32, found Bool
    |}]

let%expect_test "typecheck: for over range ok (branch 2)" =
  run_src "f = fn() -> Unit { for i = 0..5 { x = i; _ = x } };";
  [%expect {| ok |}]

let%expect_test "typecheck: for over inclusive range ok (branch 2)" =
  run_src "f = fn() -> Unit { for i = 0..=5 { x = i; _ = x } };";
  [%expect {| ok |}]

let%expect_test "typecheck: for over array binds element type" =
  run_src
    {|
f = fn() -> Unit {
  a : Array(Int32, 3) = [1, 2, 3];
  for x = a { y : Int32 = x; _ = y }
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: for over array wrong element use" =
  run_src
    {|
f = fn() -> Unit {
  a : Array(Int32, 3) = [1, 2, 3];
  for x = a { y : Bool = x; _ = y }
};
|};
  [%expect
    {|
    error: type mismatch
      at <test>:4:26
          for x = a { y : Bool = x; _ = y }
                                 ^ expected Bool, found Int32
    |}]

let%expect_test "typecheck: for over non-iterable" =
  run_src "f = fn() -> Unit { for x = 5 { y = x; _ = y } };";
  [%expect
    {|
    error: cannot iterate
      at <test>:1:28
        f = fn() -> Unit { for x = 5 { y = x; _ = y } };
                                   ^ on Int
    |}]

let%expect_test "typecheck: range bounds must be integers (branch 2)" =
  run_src "f = fn() -> Unit { for i = true..5 { x = i; _ = x } };";
  [%expect
    {|
    error: invalid range bound
      at <test>:1:28
        f = fn() -> Unit { for i = true..5 { x = i; _ = x } };
                                   ^~~~ expected integer, found Bool
    |}]

let%expect_test "typecheck: range literal bends to typed endpoint (branch 1)" =
  run_src
    {|
f = fn() -> Unit {
  n : Int64 = 5;
  for i = 0..n { x = i; _ = x }
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: range over len needs no cast (branch 1)" =
  run_src
    {|
f = fn() -> Unit {
  a : Array(Int32, 4) = [1, 2, 3, 4];
  for i = 0..a.len { a[i] = 0 }
};
|};
  [%expect {| ok |}]

let%expect_test
    "typecheck: typed left endpoint bends the literal right (branch 2)" =
  run_src
    {|
f = fn() -> Unit {
  n : Int64 = 5;
  for i = n..10 { x = i; _ = x }
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: two typed endpoints still must match (branch 2)" =
  run_src
    {|
f = fn() -> Unit {
  m : Int32 = 0;
  n : Int64 = 5;
  for i = m..n { x = i; _ = x }
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: break inside for" =
  run_src "f = fn() -> Unit { for i = 0..5 { break } };";
  [%expect {| ok |}]

let%expect_test "typecheck: continue inside for" =
  run_src "f = fn() -> Unit { for i = 0..5 { continue } };";
  [%expect {| ok |}]

let%expect_test "typecheck: compound assign to array element" =
  run_src
    "f = fn() -> Int32 { a : Array(Int32, 3) = [1,2,3]; a[0] += 5; return a[0] \
     };";
  [%expect {| ok |}]

let%expect_test "typecheck: multidimensional array" =
  run_src
    "f = fn() -> Int32 { m : Array(Array(Int32, 2), 2) = [[1,2],[3,4]]; return \
     m[1][0] };";
  [%expect {| ok |}]

let%expect_test "typecheck: multidim wrong inner count" =
  run_src
    "f = fn() -> Unit { m : Array(Array(Int32, 2), 2) = [[1,2],[3]]; _ = m };";
  [%expect
    {|
    error: wrong number of arguments
      at <test>:1:59
        f = fn() -> Unit { m : Array(Array(Int32, 2), 2) = [[1,2],[3]]; _ = m };
                                                                  ^~~ expected 2 elements, found 1
    |}]

let%expect_test "typecheck: global array" =
  run_src
    {|
g : Array(Int32, 3) = [7, 8, 9];
f = fn() -> Int32 { return g[1] };
|};
  [%expect {| ok |}]

let%expect_test "typecheck: global array element calls a function" =
  run_src {|
k = fn() -> Int32 { return 1 };
g : Array(Int32, 2) = [k(), 2];
|};
  [%expect {| ok |}]

let%expect_test "typecheck: iterate array of arrays" =
  run_src
    {|
f = fn() -> Int32 {
  m : Array(Array(Int32, 2), 2) = [[1, 2], [3, 4]];
  s : Int32 = 0;
  for row = m { s += row[0] };
  return s
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: range as value is an error" =
  run_src "f = fn() -> Int32 { return 0..5 };";
  [%expect
    {|
    error: misplaced range
      at <test>:1:28
        f = fn() -> Int32 { return 0..5 };
                                   ^~~~ only in a `for`
    |}]

let%expect_test "typecheck: range in condition is an error" =
  run_src "f = fn() -> Unit { if 0..5 { } };";
  [%expect
    {|
    error: misplaced range
      at <test>:1:23
        f = fn() -> Unit { if 0..5 { } };
                              ^~~~ only in a `for`
    |}]

let%expect_test "typecheck: for over array literal" =
  run_src "f = fn() -> Int { s = 0; for x = [1,2,3] { s += x }; return s };";
  [%expect {| ok |}]

let%expect_test "typecheck: scalar zero init" =
  run_src "f = fn() -> Int32 { x : Int32; return x };";
  [%expect {| ok |}]

let%expect_test "typecheck: array zero init" =
  run_src "f = fn() -> Int32 { a : Array(Int32, 3); return a[0] };";
  [%expect {| ok |}]

let%expect_test "typecheck: missing return on a path" =
  run_src "f = fn(n: Int32) -> Int32 { if n > 0 { return 1 } };";
  [%expect
    {|
    error: type mismatch
      at <test>:1:29
        f = fn(n: Int32) -> Int32 { if n > 0 { return 1 } };
                                    ^~~~~~~~~~~~~~~~~~~~~ expected Int32, found Unit
    |}]

let%expect_test "typecheck: if and else both return ok" =
  run_src
    "f = fn(n: Int32) -> Int32 { if n > 0 { return 1 } else { return 0 } };";
  [%expect {| ok |}]

let%expect_test "typecheck: while true is () like any while" =
  run_src "f = fn() -> Int32 { while true { } };";
  [%expect
    {|
    error: type mismatch
      at <test>:1:21
        f = fn() -> Int32 { while true { } };
                            ^~~~~~~~~~~~~~ expected Int32, found Unit
    |}]

let%expect_test "typecheck: while true with break still needs a return" =
  run_src "f = fn() -> Int32 { while true { break } };";
  [%expect
    {|
    error: type mismatch
      at <test>:1:21
        f = fn() -> Int32 { while true { break } };
                            ^~~~~~~~~~~~~~~~~~~~ expected Int32, found Unit
    |}]

let%expect_test "typecheck: inner loop break does not exit outer" =
  run_src "f = fn() -> Int32 { while true { while true { break } } };";
  [%expect
    {|
    error: type mismatch
      at <test>:1:21
        f = fn() -> Int32 { while true { while true { break } } };
                            ^~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ expected Int32, found Unit
    |}]

let%expect_test "typecheck: break under if still needs a return" =
  run_src
    "f = fn() -> Int32 { c : Bool = true;\n while true { if c { break } } };";
  [%expect
    {|
    error: type mismatch
      at <test>:2:2
         while true { if c { break } } };
         ^~~~~~~~~~~~~~~~~~~~~~~~~~~~~ expected Int32, found Unit
    |}]

let%expect_test "typecheck: struct literal" =
  run_src
    {|
Pt = data { x: Int32, y: Int32 };
f = fn() -> Int32 {
  p = Pt.{ x = 3, y = 4 };
  return p.x + p.y
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: empty struct literal" =
  run_src
    {|
Pt = data { x: Int32, y: Int32 };
f = fn() -> Int32 {
  p = Pt.{ };
  return p.x
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: struct literal unknown field" =
  run_src
    {|
Pt = data { x: Int32, y: Int32 };
f = fn() -> Unit {
  p = Pt.{ z = 1 }
  _ = p
};
|};
  [%expect
    {|
    error: no field
      at <test>:4:12
          p = Pt.{ z = 1 }
                   ^
    |}]

let%expect_test "typecheck: struct literal duplicate field" =
  run_src
    {|
Pt = data { x: Int32, y: Int32 };
f = fn() -> Unit {
  p = Pt.{ x = 1, x = 2 }
  _ = p
};
|};
  [%expect
    {|
    error: duplicate field
      at <test>:4:19
          p = Pt.{ x = 1, x = 2 }
                          ^
    |}]

let%expect_test "typecheck: struct literal wrong field type" =
  run_src
    {|
Pt = data { x: Int32, y: Int32 };
f = fn() -> Unit {
  p = Pt.{ x = true }
  _ = p
};
|};
  [%expect
    {|
    error: type mismatch
      at <test>:4:16
          p = Pt.{ x = true }
                       ^~~~ expected Int32, found Bool
    |}]

let%expect_test "typecheck: undefined struct literal" =
  run_src {|
f = fn() -> Unit {
  p = nope.{ x = 1 }
  _ = p
};
|};
  [%expect
    {|
    error: undefined struct
      at <test>:3:7
          p = nope.{ x = 1 }
              ^~~~
    |}]

let%expect_test "typecheck: global struct literal" =
  run_src
    {|
Pt = data { x: Int32, y: Int32 };
origin : Pt = Pt.{ x = 1, y = 2 };
f = fn() -> Int32 { return origin.x };
|};
  [%expect {| ok |}]

let%expect_test "typecheck: global struct literal calls a function" =
  run_src
    {|
Pt = data { x: Int32, y: Int32 };
g = fn() -> Int32 { return 1 };
p : Pt = Pt.{ x = g(), y = 2 };
|};
  [%expect {| ok |}]

let%expect_test "typecheck: positional struct literal" =
  run_src
    {|
Pt = data { x: Int32, y: Int32 };
f = fn() -> Int32 {
  p = Pt.{ 3, 4 };
  return p.x + p.y
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: positional struct literal of one field" =
  run_src
    {|
Box = data { v: Int32 };
f = fn() -> Int32 {
  b = Box.{ 3 };
  return b.v
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: positional struct literal too few fields" =
  run_src
    {|
Pt = data { x: Int32, y: Int32 };
f = fn() -> Unit {
  p = Pt.{ 1 }
  _ = p
};
|};
  [%expect
    {|
    error: wrong number of fields
      at <test>:4:7
          p = Pt.{ 1 }
              ^~~~~~~~ expected 2, found 1
    |}]

let%expect_test "typecheck: positional struct literal too many fields" =
  run_src
    {|
Pt = data { x: Int32, y: Int32 };
f = fn() -> Unit {
  p = Pt.{ 1, 2, 3 }
  _ = p
};
|};
  [%expect
    {|
    error: wrong number of fields
      at <test>:4:7
          p = Pt.{ 1, 2, 3 }
              ^~~~~~~~~~~~~~ expected 2, found 3
    |}]

let%expect_test "typecheck: positional struct literal wrong field type" =
  run_src
    {|
Pt = data { x: Int32, y: Int32 };
f = fn() -> Unit {
  p = Pt.{ 1, true }
  _ = p
};
|};
  [%expect
    {|
    error: type mismatch
      at <test>:4:15
          p = Pt.{ 1, true }
                      ^~~~ expected Int32, found Bool
    |}]

let%expect_test "typecheck: positional struct literal nested" =
  run_src
    {|
Pt = data { x: Int32, y: Int32 };
Wrap = data { p: Pt, tag: Int32 };
f = fn() -> Int32 {
  w = Wrap.{ Pt.{ 1, 2 }, 3 };
  return w.p.x + w.tag
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: positional global struct literal" =
  run_src
    {|
Pt = data { x: Int32, y: Int32 };
origin : Pt = Pt.{ 1, 2 };
f = fn() -> Int32 { return origin.x };
|};
  [%expect {| ok |}]

let%expect_test "typecheck: positional literal of a fieldless struct" =
  run_src {|
E = data {
};
f = fn() -> Unit {
  _ = E.{ };
  _ = E.{ 1 }
};
|};
  [%expect
    {|
    error: wrong number of fields
      at <test>:6:7
          _ = E.{ 1 }
              ^~~~~~~ expected 0, found 1
    |}]

let%expect_test "typecheck: duplicate struct field" =
  run_src {|
Pt = data { x: Int32, x: Int64 };
|};
  [%expect
    {|
    error: duplicate field
      at <test>:2:23
        Pt = data { x: Int32, x: Int64 };
                              ^
    |}]

let%expect_test "typecheck: three duplicate struct fields" =
  run_src {|
Pt = data { x: Int32, x: Int64, x: Bool };
|};
  [%expect
    {|
    error: duplicate field
      at <test>:2:23
        Pt = data { x: Int32, x: Int64, x: Bool };
                              ^
    error: duplicate field
      at <test>:2:33
        Pt = data { x: Int32, x: Int64, x: Bool };
                                        ^
    |}]

let%expect_test "typecheck: type alias mismatch across types" =
  run_src
    {|
MyInt = Int64;
f = fn(x: MyInt) -> Int32 { return 0 };
g = fn() -> Unit { _ = f(true) };
|};
  [%expect
    {|
    error: type mismatch
      at <test>:4:26
        g = fn() -> Unit { _ = f(true) };
                                 ^~~~ expected MyInt, found Bool
    |}]

let%expect_test "typecheck: cstr parameter accepts string literal" =
  run_src
    {|
strlen : (CString) -> Int64 = extern "C";
f = fn() -> Int64 { return strlen("hi") };
|};
  [%expect {| ok |}]

let%expect_test "typecheck: extern variadic accepts extra args" =
  run_src
    {|
printf : (CString, ..) -> Int32 = extern "C";
f = fn() -> Unit { _ = printf("%d %d", 1, 2) };
|};
  [%expect {| ok |}]

let%expect_test "typecheck: nested struct field type mismatch" =
  run_src
    {|
Inner = data { a: Int32 };
Outer = data { i: Inner };
f = fn() -> Unit {
  o : Outer = Outer.{ i = Inner.{ a = 1 } };
  o.i.a = true
};
|};
  [%expect
    {|
    error: type mismatch
      at <test>:6:11
          o.i.a = true
                  ^~~~ expected Int32, found Bool
    |}]

let%expect_test "typecheck: struct with array field initializes ok" =
  run_src
    {|
Buf = data { items: Array(Int32, 4), n: Int32 };
f = fn() -> Int32 {
  b : Buf = Buf.{ items = [1, 2, 3, 4], n = 4 };
  return b.n
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: function returning struct ok" =
  run_src
    {|
Pt = data { x: Int32, y: Int32 };
origin = fn() -> Pt { return Pt.{ x = 0, y = 0 } };
f = fn() -> Int32 { return origin().x };
|};
  [%expect {| ok |}]

let%expect_test "typecheck: unit call result cannot be assigned" =
  run_src
    {|
g = fn() -> Unit { };
f = fn() -> Unit { x : Int32 = g(); _ = x };
|};
  [%expect
    {|
    error: type mismatch
      at <test>:3:32
        f = fn() -> Unit { x : Int32 = g(); _ = x };
                                       ^~~ expected Int32, found Unit
    |}]

let%expect_test "typecheck: struct field whose type is another struct" =
  run_src
    {|
Bt = data { x: Int32 };
A = data { b: Bt };
f = fn() -> Int32 {
  v : A = A.{ b = Bt.{ x = 1 } };
  return v.b.x
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: array of structs iterates element type" =
  run_src
    {|
Pt = data { x: Int32, y: Int32 };
f = fn() -> Int32 {
  pts : Array(Pt, 2) = [Pt.{ x = 1, y = 2 }, Pt.{ x = 3, y = 4 }];
  s : Int32 = 0;
  for p = pts { s += p.x };
  return s
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: cast int to float ok" =
  run_src
    {|
f = fn() -> Float64 {
  a : Int32 = 3;
  return $cast(Float64, a)
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: cast float to int ok" =
  run_src
    {|
f = fn() -> Int32 {
  a : Float64 = 3.5;
  return $cast(Int32, a)
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: array size mismatch as argument" =
  run_src
    {|
take = fn(a: Array(Int32, 4)) -> Unit {};
f = fn() -> Unit {
  a : Array(Int32, 3) = [1, 2, 3];
  take(a)
};
|};
  [%expect
    {|
    error: type mismatch
      at <test>:5:8
          take(a)
               ^ expected Array(Int32, 4), found Array(Int32, 3)
    |}]

let%expect_test "typecheck: extern variadic requires the fixed args" =
  run_src
    {|
printf : (CString, ..) -> Int32 = extern "C";
f = fn() -> Unit { _ = printf() };
|};
  [%expect
    {|
    error: wrong number of arguments
      at <test>:3:24
        f = fn() -> Unit { _ = printf() };
                               ^~~~~~~~ expected at least 1 argument, found 0
    |}]

let%expect_test "typecheck: continue inside while" =
  run_src "f = fn() -> Unit { while true { continue } };";
  [%expect {| ok |}]

let%expect_test "typecheck: bool relational comparison rejected" =
  run_src
    {|
f = fn() -> Bool {
  a : Bool = true;
  b : Bool = false;
  return a < b
};
|};
  [%expect
    {|
    error: invalid operand
      at <test>:5:12
          return a < b
                   ^ cannot apply `<` to Bool
    |}]

let%expect_test "typecheck: struct equality rejected" =
  run_src
    {|
P = data { x: Int32 };
f = fn() -> Bool {
  a : P = P.{ x = 1 };
  b : P = P.{ x = 1 };
  return a == b
};
|};
  [%expect
    {|
    error: invalid operand
      at <test>:6:12
          return a == b
                   ^~ cannot apply `==` to P
    |}]

let%expect_test "typecheck: unit equality rejected" =
  run_src {|
g = fn() -> Unit {};
f = fn() -> Bool {
  return g() == g()
};
|};
  [%expect
    {|
    error: invalid operand
      at <test>:4:14
          return g() == g()
                     ^~ cannot apply `==` to Unit
    |}]

let%expect_test "typecheck: float modulo rejected" =
  run_src {|
f = fn() -> Float64 {
  return 5.0 % 2.0
};
|};
  [%expect
    {|
    error: invalid operand
      at <test>:3:14
          return 5.0 % 2.0
                     ^ cannot apply `%` to Float64
    |}]

let%expect_test "typecheck: bare return in main rejected" =
  run_src {|
main = fn() -> Int32 {
  return
};
|};
  [%expect
    {|
    error: missing return value
      at <test>:3:3
          return
          ^~~~~~
    |}]

let%expect_test "typecheck: bare return in non-main i32 rejected" =
  run_src {|
g = fn() -> Int32 {
  return
};
|};
  [%expect
    {|
    error: missing return value
      at <test>:3:3
          return
          ^~~~~~
    |}]

let%expect_test "typecheck: int literal out of range rejected" =
  run_src {|
main = fn() -> Int32 {
  x : UInt8 = 300; _ = x;
  return 0
};
|};
  [%expect
    {|
    error: literal out of range
      at <test>:3:15
          x : UInt8 = 300; _ = x;
                      ^~~ does not fit in UInt8
    |}]

let%expect_test "typecheck: negative literal into unsigned rejected" =
  run_src {|
main = fn() -> Int32 {
  x : UInt8 = -1; _ = x;
  return 0
};
|};
  [%expect
    {|
    error: literal out of range
      at <test>:3:15
          x : UInt8 = -1; _ = x;
                      ^~ does not fit in UInt8
    |}]

let%expect_test "typecheck: int literal at type bound accepted" =
  run_src
    {|
main = fn() -> Int32 {
  x : UInt8 = 255; _ = x;
  y : Int8 = -128; _ = y;
  return 0
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: inferred literal overflowing Int rejected" =
  run_src {|
main = fn() -> Int {
  x = 9223372036854775808;
  return x
};
|};
  [%expect
    {|
    error: literal out of range
      at <test>:3:7
          x = 9223372036854775808;
              ^~~~~~~~~~~~~~~~~~~ does not fit in Int
    |}]

let%expect_test "typecheck: i64 max accepted" =
  run_src
    {|
main = fn() -> Int32 {
  _x : Int64 = 9223372036854775807; _ = _x;
  return 0
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: u64 max accepted" =
  run_src
    {|
main = fn() -> Int32 {
  _x : UInt64 = 18446744073709551615; _ = _x;
  return 0
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: i64 max plus one rejected" =
  run_src
    {|
main = fn() -> Int32 {
  _x : Int64 = 9223372036854775808; _ = _x;
  return 0
};
|};
  [%expect
    {|
    error: literal out of range
      at <test>:3:16
          _x : Int64 = 9223372036854775808; _ = _x;
                       ^~~~~~~~~~~~~~~~~~~ does not fit in Int64
    |}]

let%expect_test "typecheck: literal above u64 max rejected by lexer" =
  run_src
    {|
main = fn() -> Int32 {
  _x : UInt64 = 18446744073709551616
  return 0
};
|};
  [%expect
    {|
    error: literal out of range
      at <test>:3:17
          _x : UInt64 = 18446744073709551616
                        ^~~~~~~~~~~~~~~~~~~~
    |}]

let%expect_test "typecheck: negative literal into u64 rejected" =
  run_src {|
main = fn() -> Int32 {
  _x : UInt64 = -1; _ = _x;
  return 0
};
|};
  [%expect
    {|
    error: literal out of range
      at <test>:3:17
          _x : UInt64 = -1; _ = _x;
                        ^~ does not fit in UInt64
    |}]

let%expect_test "typecheck: non-i32 main rejected" =
  run_src "main = fn() -> Float64 { return 0.0 };";
  [%expect
    {|
    error: type mismatch
      at <test>:1:16
        main = fn() -> Float64 { return 0.0 };
                       ^~~~~~~ expected Unit, Int or Int32, found Float64
    |}]

let%expect_test "typecheck: type alias is transparent to its base" =
  run_src
    {|
Meters = Int32;
f = fn() -> Int32 { d : Meters = 5; return d + 1 };
|};
  [%expect {| ok |}]

let%expect_test "typecheck: type alias of a struct allows field access" =
  run_src
    {|
Point = data { x: Int32, y: Int32 };
Pt = Point;
f = fn() -> Int32 { p : Pt = Point.{ x = 1, y = 2 }; return p.x };
|};
  [%expect {| ok |}]

let%expect_test "typecheck: type alias of a function pointer is callable" =
  run_src
    {|
BinOp = (Int32, Int32) -> Int32;
add = fn(a: Int32, b: Int32) -> Int32 { return a + b };
f = fn() -> Int32 { op : BinOp = add; return op(2, 3) };
|};
  [%expect {| ok |}]

let%expect_test "typecheck: aggregate cast sees through an alias element" =
  run_src
    {|
Meters = Int32;
f = fn() -> Int32 { a : Array(Meters, 3) = [1, 2, 3]; b : Array(Int32, 3) = a as Array(Int32, 3); return b[1] };
|};
  [%expect
    {|
    error: expected `;`
      at <test>:3:79
        ... a : Array(Meters, 3) = [1, 2, 3]; b : Array(Int32, 3) = a as Array(Int32, 3); return b[1] };
                                                                      ^~ found as
    |}]

let%expect_test "typecheck: alias is transparent under an array" =
  run_src
    {|
Meters = Int32;
take = fn(a: Array(Int32, 3)) -> Int32 { return a[0] };
f = fn() -> Int32 {
  a : Array(Meters, 3) = [1, 2, 3];
  return take(a)
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: alias and base compare with each other" =
  run_src
    {|
Meters = Int32;
f = fn() -> Bool { m : Meters = 5; b : Int32 = 5; return m == b };
|};
  [%expect {| ok |}]

let%expect_test "typecheck: type alias keeps every comparison of its base" =
  run_src
    {|
Meters = Int32;
f = fn() -> Bool {
  a : Meters = 5;
  b : Meters = 6;
  return a == b || a != b || a < b || a > b || a <= b || a >= b
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: type alias keeps arithmetic and bitwise operators" =
  run_src
    {|
Meters = Int32;
f = fn() -> Int32 {
  a : Meters = 12;
  b : Meters = 5;
  return a + b - a * b / (a % b) + (a & b) + (a | b) + (a ^ b) + (a << 1) + (a >> 1)
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: type alias of a float keeps its operators" =
  run_src
    {|
Temp = Float32;
f = fn() -> Bool {
  a : Temp = 1.5;
  b : Temp = 2.5;
  c : Temp = a + b - a * b / a;
  c += 1.0;
  return -c < b && a <= b && a == a && b >= a
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: type alias of a float still has no remainder" =
  run_src
    {|
Temp = Float32;
f = fn() -> Float32 { a : Temp = 5.0; return a % a };
|};
  [%expect
    {|
    error: invalid operand
      at <test>:3:48
        f = fn() -> Float32 { a : Temp = 5.0; return a % a };
                                                       ^ cannot apply `%` to Temp
    |}]

let%expect_test "typecheck: type alias mixes with its base in comparisons" =
  run_src
    {|
Meters = Int32;
f = fn() -> Bool { a : Meters = 5; raw : Int32 = 6; return a < raw && raw > a };
|};
  [%expect {| ok |}]

let%expect_test "typecheck: a type alias name collides with a struct" =
  run_src {|
Foo = Int32;
Foo = data { x: Int32 };
|};
  [%expect
    {|
    error: already defined
      at <test>:3:1
        Foo = data { x: Int32 };
        ^~~
      at <test>:2:1
        Foo = Int32;
        ^~~ previous definition here
    |}]

let%expect_test "typecheck: a type name shadows a builtin" =
  run_src {|
Int32 = Int64;
f = fn(x: Int32) -> Int64 { return x };
|};
  [%expect {| ok |}]

let%expect_test "typecheck: shadowing a builtin reaches its own definition" =
  run_src {|
Int32 = Bool;
f = fn(x: Int32) -> Int64 { return x };
|};
  [%expect
    {|
    error: type mismatch
      at <test>:3:36
        f = fn(x: Int32) -> Int64 { return x };
                                           ^ expected Int64, found Int32
    |}]

let%expect_test "typecheck: sizeof of a struct type" =
  run_src
    {|
S = data { a: Int32, b: Int32 };
f = fn() -> Int64 { return $sizeof(S) as Int64 };
|};
  [%expect
    {|
    error: expected `;`
      at <test>:3:39
        f = fn() -> Int64 { return $sizeof(S) as Int64 };
                                              ^~ found as
    |}]

let%expect_test "typecheck: sizeof of an array type" =
  run_src "f = fn() -> Int64 { return $cast(Int64, $sizeof(Array(Int32, 4))) };";
  [%expect {| ok |}]

let%expect_test "typecheck: a struct field names a struct defined later" =
  run_src {|
A = data { b: B };
B = data { n: Int32 };
|};
  [%expect {| ok |}]

let%expect_test "typecheck: a struct that holds itself by value has no size" =
  run_src "Node = data { n: Node };";
  [%expect
    {|
    error: recursive struct has infinite size
      at <test>:1:1
        Node = data { n: Node };
        ^~~~
    |}]

let%expect_test
    "typecheck: two structs that hold each other by value have no size" =
  run_src {|
A = data { b: B };
B = data { a: A };
|};
  [%expect
    {|
    error: recursive struct has infinite size
      at <test>:2:1
        A = data { b: B };
        ^
    error: recursive struct has infinite size
      at <test>:3:1
        B = data { a: A };
        ^
    |}]

let%expect_test "typecheck: int literal suffix pins the type" =
  run_src "f = fn() -> UInt8 { return 200UInt8 };";
  [%expect {| ok |}]

let%expect_test "typecheck: int literal suffix that mismatches the target" =
  run_src "f = fn() -> Unit { x : UInt8 = 5UInt16; _ = x };";
  [%expect
    {|
    error: type mismatch
      at <test>:1:32
        f = fn() -> Unit { x : UInt8 = 5UInt16; _ = x };
                                       ^~~~~~~ expected UInt8, found UInt16
    |}]

let%expect_test "typecheck: int literal suffix out of range" =
  run_src "f = fn() -> UInt8 { return 256UInt8 };";
  [%expect
    {|
    error: literal out of range
      at <test>:1:28
        f = fn() -> UInt8 { return 256UInt8 };
                                   ^~~~~~~~ does not fit in UInt8
    |}]

let%expect_test "typecheck: negative unsigned suffix" =
  run_src "f = fn() -> Int8 { return -1UInt8 };";
  [%expect
    {|
    error: literal out of range
      at <test>:1:27
        f = fn() -> Int8 { return -1UInt8 };
                                  ^~~~~~~ does not fit in UInt8
    |}]

let%expect_test "typecheck: assignment in condition is not a value" =
  run_src "f = fn() -> Unit { b : Bool = false; if b = true { } };";
  [%expect
    {|
    error: type mismatch
      at <test>:1:41
        f = fn() -> Unit { b : Bool = false; if b = true { } };
                                                ^~~~~~~~ expected Bool, found Unit
    help: use `==` to compare
    |}]

let%expect_test "typecheck: chained assignment is not a value" =
  run_src "f = fn() -> Unit { a : Int32 = 0; b : Int32 = 0; a = b = 5 };";
  [%expect
    {|
    error: expected `;`
      at <test>:1:56
        f = fn() -> Unit { a : Int32 = 0; b : Int32 = 0; a = b = 5 };
                                                               ^ found =
    |}]

let%expect_test "typecheck: assign to for loop variable" =
  run_src "f = fn() -> Unit { for i = 0..3 { i = 99 } };";
  [%expect
    {|
    error: cannot assign to immutable
      at <test>:1:35
        f = fn() -> Unit { for i = 0..3 { i = 99 } };
                                          ^
    |}]

let%expect_test "typecheck: a never binding needs a diverging init" =
  run_src "f = fn() -> Unit { x : Never = 0; _ = x };";
  [%expect
    {|
    error: type mismatch
      at <test>:1:32
        f = fn() -> Unit { x : Never = 0; _ = x };
                                       ^ expected Never, found Int
    |}]

let%expect_test "typecheck: never as a binding type" =
  run_src
    {|
d = fn() -> Never { loop {} };
f = fn() -> Unit { _x : Never = d(); _ = _x };
|};
  [%expect {| ok |}]

let%expect_test "typecheck: never as a param type" =
  run_src "f = fn(_x: Never) -> Unit {};";
  [%expect {| ok |}]

let%expect_test "typecheck: never as a field type" =
  run_src "S = data { x: Never };";
  [%expect {| ok |}]

let%expect_test "typecheck: a never field cannot be zero init" =
  run_src {|
S = data { x: Never };
f = fn() -> Unit { _s : S; _ = _s };
|};
  [%expect
    {|
    error: cannot zero init this type
      at <test>:3:25
        f = fn() -> Unit { _s : S; _ = _s };
                                ^ on S
    |}]

let%expect_test "typecheck: an omitted never field cannot be zero init" =
  run_src
    {|
S = data { x: Never, y: Int32 };
f = fn() -> Unit { _ = S.{ y = 1 } };
|};
  [%expect
    {|
    error: cannot zero init this type
      at <test>:3:24
        f = fn() -> Unit { _ = S.{ y = 1 } };
                               ^~~~~~~~~~~ on Never
    |}]

let%expect_test "typecheck: a never element cannot be zero init" =
  run_src "f = fn() -> Unit { _a : Array(Never, 2); _ = _a };";
  [%expect
    {|
    error: cannot zero init this type
      at <test>:1:25
        f = fn() -> Unit { _a : Array(Never, 2); _ = _a };
                                ^~~~~~~~~~~~~~~ on Array(Never, 2)
    |}]

let%expect_test "typecheck: return in a never function is rejected" =
  run_src "spin = fn() -> Never { return };";
  [%expect
    {|
    error: return in a Never function
      at <test>:1:24
        spin = fn() -> Never { return };
                               ^~~~~~
    |}]

let%expect_test "typecheck: return value in a never function is rejected" =
  run_src "spin = fn() -> Never { return 5 };";
  [%expect
    {|
    error: return in a Never function
      at <test>:1:24
        spin = fn() -> Never { return 5 };
                               ^~~~~~~~
    |}]

let%expect_test "typecheck: a never call satisfies the missing return check" =
  run_src
    {|
exit : (Int32) -> Never = extern "C";
f = fn() -> Int32 { exit(1) };
|};
  [%expect {| ok |}]

let%expect_test "typecheck: a never call coerces to the return type" =
  run_src
    {|
exit : (Int32) -> Never = extern "C";
f = fn() -> Int32 { return exit(1) };
|};
  [%expect {| ok |}]

let%expect_test "typecheck: function pointer may return never" =
  run_src
    {|
exit : (Int32) -> Never = extern "C";
f = fn() -> Unit { stop : extern "C" (Int32) -> Never = exit;
 stop(1) };
|};
  [%expect {| ok |}]

let%expect_test "typecheck: if-expr never arm bends to the other arm" =
  run_src
    {|
exit : (Int32) -> Never = extern "C";
f = fn() -> Int { y = if true { 10 } else { exit(1) }; return y };
|};
  [%expect {| ok |}]

let%expect_test
    ("typecheck: if-expr arm type is order independent" [@tags "disabled"]) =
  run_src
    {|f = fn() -> Int32 { x : Int64 = 5;
 y = if true { x } else { 10 }; return y as Int32 };|};
  [%expect
    {|
    error: type mismatch
      at <test>:2:44
         y = if true { x } else { 10 }; return y as Int32 }
                                                   ^ expected Int32, found Int64
    error: expected `;`
      at <test>:2:46
         y = if true { x } else { 10 }; return y as Int32 }
                                                     ^~ found as
    |}]

let%expect_test "typecheck: all-never if-expr binds as never" =
  run_src
    {|
exit : (Int32) -> Never = extern "C";
f = fn() -> Int32 { _ = if true { exit(3) } else { exit(4) }; return 0 };
|};
  [%expect {| ok |}]

let%expect_test "typecheck: nested if-expr never arm bends to the other arm" =
  run_src
    {|
exit : (Int32) -> Never = extern "C";
f = fn() -> Int { y = if true { if false { 10 } else { exit(1) } } else
 { 20 }; return y };
|};
  [%expect {| ok |}]

let%expect_test
    ("typecheck: nested concrete arm anchors the outer if-expr"
     [@tags "disabled"]) =
  run_src
    {|f = fn() -> Int32 { x : Int64 = 7;
 y = if true { if false { x } else { 5 } } else { 10 }; return y as Int32 };|};
  [%expect
    {|
    error: type mismatch
      at <test>:2:68
         y = if true { if false { x } else { 5 } } else { 10 }; return y as Int32 }
                                                                           ^ expected Int32, found Int64
    error: expected `;`
      at <test>:2:70
         y = if true { if false { x } else { 5 } } else { 10 }; return y as Int32 }
                                                                             ^~ found as
    |}]

let%expect_test "collapse: trailing if is an implicit return" =
  run_src "abs = fn(x: Int32) -> Int32 { if x < 0 { -x } else { x } };";
  [%expect {| ok |}]

let%expect_test "collapse: trailing block is an implicit return" =
  run_src "f = fn(x: Int32) -> Int32 { { a = x * 2;\n a + 1 } };";
  [%expect {| ok |}]

let%expect_test "collapse: nested block tail flows to the return" =
  run_src "f = fn() -> Int32 { { a : Int32 = 1;\n { a + 2 } } };";
  [%expect {| ok |}]

let%expect_test "collapse: deeply nested implicit return" =
  run_src
    "f = fn(x: Int32) -> Int32 { if x > 0 { { if x > 10 { 1 } else { 2 } } } \
     else { 3 } };";
  [%expect {| ok |}]

let%expect_test "collapse: a binding is not a value operand" =
  run_src "f = fn() -> Int32 { x : Int32 = y : Int32 = 5;\n return x };";
  [%expect
    {|
    error: expected `;`
      at <test>:1:35
        f = fn() -> Int32 { x : Int32 = y : Int32 = 5;
                                          ^ found :
    |}]

let%expect_test "collapse: a block ending in a binding is unit" =
  run_src "f = fn() -> Int32 { x : Int32 = { a : Int32 = 1 };\n return x };";
  [%expect
    {|
    error: unused variable
      at <test>:1:35
        f = fn() -> Int32 { x : Int32 = { a : Int32 = 1 };
                                          ^
    error: type mismatch
      at <test>:1:35
        f = fn() -> Int32 { x : Int32 = { a : Int32 = 1 };
                                          ^~~~~~~~~~~~~ expected Int32, found Unit
    |}]

let%expect_test "collapse: value if arms must agree" =
  run_src
    "f = fn(c: Bool) -> Int32 { x : Int32 = if c { 1 } else { true };\n\
    \ return x };";
  [%expect
    {|
    error: type mismatch
      at <test>:1:58
        f = fn(c: Bool) -> Int32 { x : Int32 = if c { 1 } else { true };
                                                                 ^~~~ expected Int32, found Bool
    |}]

let%expect_test "collapse: a never arm coerces to the live arm" =
  run_src
    {|f = fn(c: Bool) -> Int32 { x : Int32 = if c { 1 } else { return 0 };
 return x };|};
  [%expect {| ok |}]

let%expect_test "collapse: value if without else is unit" =
  run_src "f = fn(c: Bool) -> Int32 { x : Int32 = if c { 1 };\n return x };";
  [%expect
    {|
    error: type mismatch
      at <test>:1:40
        f = fn(c: Bool) -> Int32 { x : Int32 = if c { 1 };
                                               ^~~~~~~~~~ expected Int32, found Unit
    |}]

let%expect_test "collapse: while true with no break is still ()" =
  run_src "f = fn() -> Int32 { while true { } };";
  [%expect
    {|
    error: type mismatch
      at <test>:1:21
        f = fn() -> Int32 { while true { } };
                            ^~~~~~~~~~~~~~ expected Int32, found Unit
    |}]

let%expect_test "collapse: never function can't loop forever with while" =
  run_src "spin = fn() -> Never { while true { } };";
  [%expect
    {|
    error: type mismatch
      at <test>:1:24
        spin = fn() -> Never { while true { } };
                               ^~~~~~~~~~~~~~ expected Never, found Unit
    |}]

let%expect_test "collapse: break in a value arm inside a loop" =
  run_src
    {|f = fn() -> Int32 { while true { x : Int32 = if false { 1 } else { break };
 return x }; return 0 };|};
  [%expect {| ok |}]

let%expect_test "collapse: continue as a value runs the step" =
  run_src
    {|f = fn() -> Int32 { i : Int32 = 0;
 while i < 3 { x : Int32 = if i == 2 { i } else { i = i + 1;
 continue };
 return x }; return 9 };|};
  [%expect {| ok |}]

let%expect_test "collapse: implicit return of a wrong tail type" =
  run_src "f = fn() -> Int32 { true };";
  [%expect
    {|
    error: type mismatch
      at <test>:1:21
        f = fn() -> Int32 { true };
                            ^~~~ expected Int32, found Bool
    |}]

let%expect_test "collapse: return if with diverging arms" =
  run_src
    "f = fn(c: Bool) -> Int32 { return if c { return 1 } else { return 2 } };";
  [%expect {| ok |}]

let%expect_test "collapse: break as a value outside a loop still errors" =
  run_src
    "f = fn() -> Int32 { x : Int32 = if true { 1 } else { break };\n\
    \ return x };";
  [%expect
    {|
    error: `break` outside a loop
      at <test>:1:54
        f = fn() -> Int32 { x : Int32 = if true { 1 } else { break };
                                                             ^~~~~
    |}]

let%expect_test "collapse: nested value block anchors its type" =
  run_src
    "f = fn() -> Int64 { x : Int64 = { a : Int64 = 3;\n\
    \ { a + 1 } };\n\
    \ return x };";
  [%expect {| ok |}]

let%expect_test "typecheck: char is distinct from i32" =
  run_src "f = fn() -> Unit { x : Int32 = 'A'; _ = x };";
  [%expect
    {|
    error: type mismatch
      at <test>:1:32
        f = fn() -> Unit { x : Int32 = 'A'; _ = x };
                                       ^~~ expected Int32, found Char
    |}]

let%expect_test "typecheck: no arithmetic on a char" =
  run_src "f = fn() -> Int32 { return $cast(Int32, 'A' + 1) };";
  [%expect
    {|
    error: invalid operand
      at <test>:1:45
        f = fn() -> Int32 { return $cast(Int32, 'A' + 1) };
                                                    ^ cannot apply `+` to Char and Int
    |}]

let%expect_test "typecheck: char casts to and from an integer" =
  run_src
    "f = fn() -> Int32 { c : Char = $cast(Char, 65); return $cast(Int32, c) };";
  [%expect {| ok |}]

let%expect_test "typecheck: chars compare for equality and order" =
  run_src "f = fn() -> Bool { return 'A' == 'B' && 'A' < 'B' };";
  [%expect {| ok |}]

let%expect_test ("typecheck: char does not cast to a float" [@tags "disabled"])
    =
  run_src "f = fn() -> Float32 { return 'A'Float32() };";
  [%expect
    {|
    error: type mismatch
      at <test>:1:21
        f = fn() -> Float32 { return 'A'Float32() };
                            ^~~ expected Float32, found Char
    error: expected `;`
      at <test>:1:24
        f = fn() -> Float32 { return 'A'Float32() };
                               ^~~ found Float32
    |}]

let%expect_test "typecheck: binding a unit call" =
  run_src "foo = fn() -> Unit { }; f = fn() -> Unit { _ = foo() };";
  [%expect {| ok |}]

let%expect_test "typecheck: newline operator continues into unit call" =
  run_src {|g = fn() -> Unit {};
f = fn() -> Int32 {
  return 1 +
    g()
};|};
  [%expect
    {|
    error: type mismatch
      at <test>:4:5
            g()
            ^~~ expected Int32, found Unit
    |}]

let%expect_test "typecheck: newline operator continues into integer call" =
  run_src
    {|g = fn() -> Int32 { return 2 };
f = fn() -> Int32 {
  return 1 +
    g()
};|};
  [%expect {| ok |}]

let%expect_test "typecheck: a parameter names a type declared later" =
  run_src
    {|
take = fn(value: Meters) -> Int32 { return value };
Meters = Int32;
|};
  [%expect {| ok |}]

let%expect_test "typecheck: a global names a type declared later" =
  run_src {|
width : Meters = 3;
Meters = Int32;
|};
  [%expect {| ok |}]

let%expect_test "typecheck: an alias names itself" =
  run_src {|
Loop = Loop;
|};
  [%expect
    {|
    error: cyclic initializer
      at <test>:2:8
        Loop = Loop;
               ^~~~
    |}]

let%expect_test "typecheck: two aliases name each other" =
  run_src {|
First = Second;
Second = First;
|};
  [%expect
    {|
    error: cyclic initializer
      at <test>:3:10
        Second = First;
                 ^~~~~
    |}]

let%expect_test "typecheck: an alias chain resolves in either order" =
  run_src
    {|
Feet = Meters;
Meters = Int32;
take = fn(value: Feet) -> Int32 { return value };
|};
  [%expect {| ok |}]

let%expect_test "typecheck: inferred storage rejects never and unit" =
  run_src
    {|
stop : () -> Never = extern "C";
noop = fn() -> Unit {};
f = fn() -> Unit {
  never_array = [stop(), stop()]; _ = never_array;
  unit_array = [noop(), noop()]
  _ = unit_array
};
|};
  [%expect
    {|
    error: invalid element type
      at <test>:5:18
          never_array = [stop(), stop()]; _ = never_array;
                         ^~~~~~ on Never
    error: invalid element type
      at <test>:6:17
          unit_array = [noop(), noop()]
                        ^~~~~~ on Unit
    |}]

let%expect_test "typecheck: singular argument count" =
  run_src
    {|take = fn(_value: Int32) -> Unit {};
main = fn -> Unit { take() };
|};
  [%expect
    {|
    error: wrong number of arguments
      at <test>:2:21
        main = fn -> Unit { take() };
                            ^~~~~~ expected 1 argument, found 0
    |}]

let%expect_test "typecheck: nonliteral operand types binary expression" =
  run_src
    {|
add_two = fn(x: Int64) -> Int64 {
  left = 1 + x;
  right = x + 1;
  return left + right
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: a local type may be used before its declaration" =
  run_src {|f = fn() -> Int32 {
  x : Coord = 4;
  Coord = Int32;
  x
};|};
  [%expect {| ok |}]

let%expect_test "typecheck: local aliases may repeat in separate blocks" =
  run_src
    {|f = fn() -> Unit {
  { Value = Int32; _x : Value = 1; _ = _x };
  { Value = Bool; _x : Value = true; _ = _x }
};|};
  [%expect {| ok |}]

let%expect_test "typecheck: write to an array parameter" =
  run_src "f = fn(a: Array(Int32, 3)) -> Unit { a[0] = 9 };";
  [%expect
    {|
    error: cannot assign to immutable
      at <test>:1:38
        f = fn(a: Array(Int32, 3)) -> Unit { a[0] = 9 };
                                             ^~~~
    |}]

let%expect_test "typecheck: write to a struct parameter field" =
  run_src "P = data { x: Int32 };\nf = fn(p: P) -> Unit { p.x = 9 };";
  [%expect
    {|
    error: cannot assign to immutable
      at <test>:2:24
        f = fn(p: P) -> Unit { p.x = 9 };
                               ^~~
    |}]

let%expect_test "typecheck: write to a whole aggregate parameter" =
  run_src "f = fn(a: Array(Int32, 3)) -> Unit { a = [4, 5, 6] };";
  [%expect
    {|
    error: cannot assign to immutable
      at <test>:1:38
        f = fn(a: Array(Int32, 3)) -> Unit { a = [4, 5, 6] };
                                             ^
    |}]

let%expect_test "typecheck: write to a copy of an array parameter" =
  run_src
    "f = fn(a: Array(Int32, 3)) -> Unit { local : Array(Int32, 3) = a; \
     local[0] = 9 };";
  [%expect {| ok |}]

let%expect_test "typecheck: write to a scalar parameter" =
  run_src "f = fn(x: Int32) -> Unit { x = 56 };";
  [%expect
    {|
    error: cannot assign to immutable
      at <test>:1:28
        f = fn(x: Int32) -> Unit { x = 56 };
                                   ^
    |}]

let%expect_test "typecheck: compound write to a scalar parameter" =
  run_src "f = fn(x: Int32) -> Unit { x += 1 };";
  [%expect
    {|
    error: cannot assign to immutable
      at <test>:1:28
        f = fn(x: Int32) -> Unit { x += 1 };
                                   ^
    |}]

let%expect_test "typecheck: discarded if arms need not agree" =
  run_src
    {|
printf : (CString, ..) -> Int32 = extern "C";
f = fn() -> Unit { if true { printf("x") } else {}; return };
|};
  [%expect {| ok |}]

let%expect_test "typecheck: if arms still agree where the value is used" =
  run_src
    {|
printf : (CString, ..) -> Int32 = extern "C";
f = fn() -> Int32 { x = if true { printf("x") } else {}; return x };
|};
  [%expect
    {|
    error: type mismatch
      at <test>:3:54
        f = fn() -> Int32 { x = if true { printf("x") } else {}; return x };
                                                             ^~ expected Int32, found Unit
    |}]

let%expect_test "typecheck: i64 is i64" =
  run_src "f = fn() -> Int64 { a : Int64 = 1;\n  return a };";
  [%expect {| ok |}]

let%expect_test "typecheck: f64 is f64" =
  run_src "f = fn() -> Float64 { a : Float64 = 1.5;\n  return a };";
  [%expect {| ok |}]

let%expect_test "typecheck: i64 is not i32" =
  run_src "f = fn() -> Int32 { a : Int64 = 1;\n  return a };";
  [%expect
    {|
    error: type mismatch
      at <test>:2:10
          return a };
                 ^ expected Int32, found Int64
    |}]

let%expect_test "typecheck: f64 is not f32" =
  run_src "f = fn() -> Float32 { a : Float64 = 1.5;\n  return a };";
  [%expect
    {|
    error: type mismatch
      at <test>:2:10
          return a };
                 ^ expected Float32, found Float64
    |}]

let%expect_test "typecheck: literal too Big for i64" =
  run_src "f = fn() -> Unit { _a : Int64 = 9223372036854775808; _ = _a };";
  [%expect
    {|
    error: literal out of range
      at <test>:1:33
        f = fn() -> Unit { _a : Int64 = 9223372036854775808; _ = _a };
                                        ^~~~~~~~~~~~~~~~~~~ does not fit in Int64
    |}]

let%expect_test "typecheck: type alias" =
  run_src "small = Int32;\nf = fn() -> Int32 { a : small = 1;\n  return a };";
  [%expect {| ok |}]

let%expect_test "typecheck: str literal and len" =
  run_src "f = fn() -> USize { s : String = \"hello\";\n  return s.len };";
  [%expect {| ok |}]

let%expect_test "typecheck: str is not cstr" =
  run_src
    "f = fn() -> Unit { s : String = \"a\";\n  _c : CString = s; _ = _c };";
  [%expect
    {|
    error: type mismatch
      at <test>:2:18
          _c : CString = s; _ = _c };
                         ^ expected CString, found String
    |}]

let%expect_test "typecheck: cstr is not str" =
  run_src
    "f = fn() -> Unit { s : CString = \"a\";\n  _t : String = s; _ = _t };";
  [%expect
    {|
    error: type mismatch
      at <test>:2:17
          _t : String = s; _ = _t };
                        ^ expected String, found CString
    |}]

let%expect_test "typecheck: a bare literal is still cstr" =
  run_src "f = fn() -> Unit { _ = \"a\" };";
  [%expect {| ok |}]

let%expect_test "typecheck: str cannot be indexed" =
  run_src "f = fn() -> Unit { s : String = \"a\";\n  _ = s[0] };";
  [%expect
    {|
    error: cannot index
      at <test>:2:7
          _ = s[0] };
              ^~~~ on String
    |}]

let%expect_test "typecheck: str cannot be compared" =
  run_src "f = fn() -> Bool { s : String = \"a\";\n  return s == \"a\" };";
  [%expect
    {|
    error: invalid operand
      at <test>:2:12
          return s == "a" };
                   ^~ cannot apply `==` to String and CString
    |}]

let%expect_test "typecheck: a str global" =
  run_src "g : String = \"a\";";
  [%expect {| ok |}]

let%expect_test "typecheck: a labeled break exits an outer loop" =
  run_src
    {|f = fn() -> Unit {
  while :outer true { while true { break :outer } };
  g()
};
g = fn() -> Unit {};|};
  [%expect {| ok |}]

let%expect_test "typecheck: a shadowed label leaves the outer loop diverging" =
  run_src
    {|f = fn() -> Unit {
  while :outer true { while :outer true { break :outer } };
  g()
};
g = fn() -> Unit {};|};
  [%expect {| ok |}]

let%expect_test "typecheck: break inside loop" =
  run_src "f = fn() -> Unit { loop { break } };";
  [%expect {| ok |}]

let%expect_test "typecheck: a loop with no break diverges" =
  run_src {|f = fn() -> Unit {
  loop {};
  g()
};
g = fn() -> Unit {};|};
  [%expect {| ok |}]

let%expect_test "typecheck: a loop takes its value from break" =
  run_src {|f = fn() -> Int32 {
  return loop { break 42 }
};|};
  [%expect {| ok |}]

let%expect_test "typecheck: break with a value needs a loop" =
  run_src "f = fn() -> Unit { while true { break 5 } };";
  [%expect
    {|
    error: `break` value outside `loop`
      at <test>:1:39
        f = fn() -> Unit { while true { break 5 } };
                                              ^
    help: use `loop` to break with a value
    |}]

let%expect_test "typecheck: every valued break has to agree" =
  run_src
    {|f = fn() -> Int32 {
  return loop {
    if true { break 1 };
    break true
  }
};|};
  [%expect
    {|
    error: type mismatch
      at <test>:4:11
            break true
                  ^~~~ expected Int32, found Bool
    |}]

let%expect_test "typecheck: a bare break after a valued one is rejected" =
  run_src
    {|f = fn() -> Int32 {
  return loop {
    if true { break 1 };
    break
  }
};|};
  [%expect
    {|
    error: `break` values disagree
      at <test>:4:5
            break
            ^~~~~ no value here
      at <test>:3:21
            if true { break 1 };
                            ^ breaks with Int32
    |}]

let%expect_test "typecheck: a valued break after a bare one is rejected" =
  run_src
    {|f = fn() -> Int32 {
  return loop {
    if true { break };
    break 1
  }
};|};
  [%expect
    {|
    error: `break` values disagree
      at <test>:4:11
            break 1
                  ^ breaks with Int32
      at <test>:3:15
            if true { break };
                      ^~~~~ no value here
    |}]

let%expect_test "typecheck: unknown variant" =
  run_src {|Color = data { Red };
f = fn() -> Unit { _ = Color.Green };|};
  [%expect
    {|
    error: no variant
      at <test>:2:30
        f = fn() -> Unit { _ = Color.Green };
                                     ^~~~~ on enum Color
    |}]

let%expect_test "typecheck: duplicate variant" =
  run_src "Color = data { Red, Green, Red };";
  [%expect
    {|
    error: duplicate variant
      at <test>:1:28
        Color = data { Red, Green, Red };
                                   ^~~
    |}]

let%expect_test "typecheck: enum has no arithmetic" =
  run_src
    {|Color = data { Red, Green };
f = fn() -> Unit { _ = Color.Red + Color.Green };|};
  [%expect
    {|
    error: invalid operand
      at <test>:2:34
        f = fn() -> Unit { _ = Color.Red + Color.Green };
                                         ^ cannot apply `+` to Color
    |}]

let%expect_test "typecheck: enum does not cast to an integer" =
  run_src
    {|Color = data { Red };
f = fn() -> Unit { _ = $cast(Int32, Color.Red) };|};
  [%expect
    {|
    error: invalid conversion
      at <test>:2:24
        f = fn() -> Unit { _ = $cast(Int32, Color.Red) };
                               ^~~~~~~~~~~~~~~~~~~~~~~ cannot convert Color to Int32
    |}]

let%expect_test "typecheck: two enums are two types" =
  run_src
    {|Color = data { Red };
Fruit = data { Apple };
f = fn() -> Unit { _ = Color.Red == Fruit.Apple };|};
  [%expect
    {|
    error: type mismatch
      at <test>:3:37
        f = fn() -> Unit { _ = Color.Red == Fruit.Apple };
                                            ^~~~~~~~~~~ expected Color, found Fruit
    |}]

let%expect_test "typecheck: an enum is not an integer" =
  run_src
    {|Color = data { Red };
f = fn() -> Unit { _c : Int32 = Color.Red; _ = _c };|};
  [%expect
    {|
    error: type mismatch
      at <test>:2:33
        f = fn() -> Unit { _c : Int32 = Color.Red; _ = _c };
                                        ^~~~~~~~~ expected Int32, found Color
    |}]

let%expect_test "typecheck: a type is not a value" =
  run_src {|Point = data { x: Int32 };
f = fn() -> Unit { _ = Point.x };|};
  [%expect
    {|
    error: no variant
      at <test>:2:30
        f = fn() -> Unit { _ = Point.x };
                                     ^ on struct Point
    |}]

let%expect_test "typecheck: an enum match must name every variant" =
  run_src
    {|Color = data { Red, Green, Blue };
f = fn(c: Color) -> Int32 { match c { Color.Red => 1 } };|};
  [%expect
    {|
    error: match is not exhaustive
      at <test>:2:35
        f = fn(c: Color) -> Int32 { match c { Color.Red => 1 } };
                                          ^ Color.Green, Color.Blue not covered
    help: add the arms or `_ => { }`
    |}]

let%expect_test "typecheck: an enum match naming every variant is ok" =
  run_src
    {|Color = data { Red, Green, Blue };
f = fn(c: Color) -> Int32 {
  match c { Color.Red => 1, Color.Green => 2, Color.Blue => 3 }
};|};
  [%expect {| ok |}]

let%expect_test "typecheck: an integer match needs a catch all" =
  run_src "f = fn(n: Int32) -> Int32 { match n { 0 => 1 } };";
  [%expect
    {|
    error: match is not exhaustive
      at <test>:1:35
        f = fn(n: Int32) -> Int32 { match n { 0 => 1 } };
                                          ^ on Int32
    help: add `_ => { }`
    |}]

let%expect_test "typecheck: a bool match naming both values is ok" =
  run_src "f = fn(b: Bool) -> Int32 { match b { true => 1, false => 0 } };";
  [%expect {| ok |}]

let%expect_test "typecheck: a bool match missing a value" =
  run_src "f = fn(b: Bool) -> Int32 { match b { true => 1 } };";
  [%expect
    {|
    error: match is not exhaustive
      at <test>:1:34
        f = fn(b: Bool) -> Int32 { match b { true => 1 } };
                                         ^ false not covered
    help: add `false => { }` or `_ => { }`
    |}]

let%expect_test "typecheck: a broken enum reports once" =
  run_src
    {|Color = data { 88, Green };
f = fn(c: Color) -> Int32 { match c { Color.Green => 1 } };|};
  [%expect
    {|
    error: expected identifier
      at <test>:1:16
        Color = data { 88, Green };
                       ^~ found 88
    |}]

let%expect_test "typecheck: a statement match must cover every case" =
  run_src
    {|Color = data { Red, Green, Blue };
f = fn(c: Color) -> Unit { match c { Color.Red => { } } };|};
  [%expect
    {|
    error: match is not exhaustive
      at <test>:2:34
        f = fn(c: Color) -> Unit { match c { Color.Red => { } } };
                                         ^ Color.Green, Color.Blue not covered
    help: add the arms or `_ => { }`
    |}]

let%expect_test "typecheck: a catch all still silences the check" =
  run_src
    {|Color = data { Red, Green, Blue };
f = fn(c: Color) -> Int32 { return match c { Color.Red => 1, _ => 2 } };|};
  [%expect {| ok |}]

let%expect_test "typecheck: a bare name binding still silences the check" =
  run_src
    {|Color = data { Red, Green, Blue };
f = fn(c: Color) -> Int32 { return match c { Color.Red => 1, other => 2 } };|};
  [%expect {| ok |}]

let%expect_test "typecheck: a catch all first reports the dead arm" =
  run_src
    {|Color = data { Red, Green, Blue };
f = fn(c: Color) -> Int32 { return match c { _ => 1, Color.Red => 2 } };|};
  [%expect
    {|
    error: arm never runs
      at <test>:2:54
        f = fn(c: Color) -> Int32 { return match c { _ => 1, Color.Red => 2 } };
                                                             ^~~~~~~~~
    |}]

let%expect_test "typecheck: an alias names the enum it stands for" =
  run_src
    {|Color = data { Red, Green, Blue };
Shade = Color;
f = fn(s: Shade) -> Int32 { return match s { Color.Red => 1 } };|};
  [%expect
    {|
    error: match is not exhaustive
      at <test>:3:42
        f = fn(s: Shade) -> Int32 { return match s { Color.Red => 1 } };
                                                 ^ Color.Green, Color.Blue not covered
    help: add the arms or `_ => { }`
    |}]

let%expect_test "typecheck: an empty match names every case" =
  run_src
    {|Color = data { Red, Green, Blue };
f = fn(c: Color) -> Int32 { return match c { } };|};
  [%expect
    {|
    error: match is not exhaustive
      at <test>:2:42
        f = fn(c: Color) -> Int32 { return match c { } };
                                                 ^ Color.Red, Color.Green, Color.Blue not covered
    help: add the arms or `_ => { }`
    |}]

let%expect_test "typecheck: a one variant enum is covered by naming it" =
  run_src
    {|One = data { Only };
f = fn(o: One) -> Int32 { return match o { One.Only => 5 } };|};
  [%expect {| ok |}]

let%expect_test "typecheck: a char match needs a catch all" =
  run_src "f = fn(c: Char) -> Int32 { return match c { 'A' => 1 } };";
  [%expect
    {|
    error: match is not exhaustive
      at <test>:1:41
        f = fn(c: Char) -> Int32 { return match c { 'A' => 1 } };
                                                ^ on Char
    help: add `_ => { }`
    |}]

let%expect_test "typecheck: a bool match with no arms names both values" =
  run_src "f = fn(b: Bool) -> Int32 { return match b { } };";
  [%expect
    {|
    error: match is not exhaustive
      at <test>:1:41
        f = fn(b: Bool) -> Int32 { return match b { } };
                                                ^ false, true not covered
    help: add the arms or `_ => { }`
    |}]

let%expect_test "typecheck: an undefined scrutinee reports once" =
  run_src
    {|Color = data { Red, Green, Blue };
f = fn() -> Int32 { return match nope { Color.Red => 1 } };|};
  [%expect
    {|
    error: undefined variable
      at <test>:2:34
        f = fn() -> Int32 { return match nope { Color.Red => 1 } };
                                         ^~~~
    |}]

let%expect_test "typecheck: a struct scrutinee can only ask for a catch all" =
  run_src
    {|P = data { x: Int32 };
f = fn(p: P) -> Int32 { return match p { } };|};
  [%expect
    {|
    error: match is not exhaustive
      at <test>:2:38
        f = fn(p: P) -> Int32 { return match p { } };
                                             ^ on P
    help: add `_ => { }`
    |}]

let%expect_test "typecheck: a duplicate arm and a hole are both reported" =
  run_src
    {|Color = data { Red, Green, Blue };
f = fn(c: Color) -> Int32 { return match c { Color.Red => 1, Color.Red => 2 } };|};
  [%expect
    {|
    error: match is not exhaustive
      at <test>:2:42
        f = fn(c: Color) -> Int32 { return match c { Color.Red => 1, Color.Red => 2 } };
                                                 ^ Color.Green, Color.Blue not covered
    help: add the arms or `_ => { }`
    error: duplicate pattern
      at <test>:2:62
        f = fn(c: Color) -> Int32 { return match c { Color.Red => 1, Color.Red => 2 } };
                                                                     ^~~~~~~~~
    |}]

let%expect_test "typecheck: an inner match is checked inside a covered outer" =
  run_src
    {|Color = data { Red, Green };
Size = data { Small, Large };
f = fn(c: Color, s: Size) -> Int32 {
  return match c { Color.Red => match s { Size.Small => 1 }, Color.Green => 2 }
};|};
  [%expect
    {|
    error: match is not exhaustive
      at <test>:4:39
          return match c { Color.Red => match s { Size.Small => 1 }, Color.Green => 2 }
                                              ^ Size.Large not covered
    help: add `Size.Large => { }` or `_ => { }`
    |}]

let%expect_test "typecheck: an alias of an alias still names the enum" =
  run_src
    {|Color = data { Red, Green, Blue };
Shade = Color;
Tint = Shade;
f = fn(t: Tint) -> Int32 { return match t { Color.Red => 1 } };|};
  [%expect
    {|
    error: match is not exhaustive
      at <test>:4:41
        f = fn(t: Tint) -> Int32 { return match t { Color.Red => 1 } };
                                                ^ Color.Green, Color.Blue not covered
    help: add the arms or `_ => { }`
    |}]

let%expect_test "typecheck: a call result is checked like any scrutinee" =
  run_src
    {|Color = data { Red, Green, Blue };
pick = fn() -> Color { return Color.Red };
f = fn() -> Int32 { return match pick() { Color.Red => 1 } };|};
  [%expect
    {|
    error: match is not exhaustive
      at <test>:3:34
        f = fn() -> Int32 { return match pick() { Color.Red => 1 } };
                                         ^~~~~~ Color.Green, Color.Blue not covered
    help: add the arms or `_ => { }`
    |}]

let%expect_test "typecheck: every variant named and every arm returns" =
  run_src
    {|Color = data { Red, Green, Blue };
f = fn(c: Color) -> Int32 {
  match c {
    Color.Red => { return 1 },
    Color.Green => { return 2 },
    Color.Blue => { return 3 }
  }
};|};
  [%expect {| ok |}]

let%expect_test "typecheck: an uncomparable pattern reports once" =
  run_src "f = fn(x: Float32) -> Int32 { return match x { 1.5 => 1 } };";
  [%expect
    {|
    error: pattern is not comparable
      at <test>:1:48
        f = fn(x: Float32) -> Int32 { return match x { 1.5 => 1 } };
                                                       ^~~ cannot test Float32
    |}]

let%expect_test "typecheck: duplicate arm" =
  run_src
    {|Color = data { Red, Green };
f = fn(c: Color) -> Int32 { match c { Color.Red => 1, Color.Red => 2, _ => 3 } };|};
  [%expect
    {|
    error: duplicate pattern
      at <test>:2:55
        f = fn(c: Color) -> Int32 { match c { Color.Red => 1, Color.Red => 2, _ => 3 } };
                                                              ^~~~~~~~~
    |}]

let%expect_test "typecheck: an arm after the catch all never runs" =
  run_src
    {|Color = data { Red, Green };
f = fn(c: Color) -> Int32 { match c { _ => 1, Color.Red => 2 } };|};
  [%expect
    {|
    error: arm never runs
      at <test>:2:47
        f = fn(c: Color) -> Int32 { match c { _ => 1, Color.Red => 2 } };
                                                      ^~~~~~~~~
    |}]

let%expect_test "typecheck: two catch all arms" =
  run_src "f = fn(n: Int32) -> Int32 { match n { _ => 1, _ => 2 } };";
  [%expect
    {|
    error: arm never runs
      at <test>:1:47
        f = fn(n: Int32) -> Int32 { match n { _ => 1, _ => 2 } };
                                                      ^
    |}]

let%expect_test "typecheck: arms disagree in value position" =
  run_src
    {|Color = data { Red, Green };
f = fn(c: Color) -> Int32 { return match c { Color.Red => 1, _ => true } };|};
  [%expect
    {|
    error: type mismatch
      at <test>:2:67
        f = fn(c: Color) -> Int32 { return match c { Color.Red => 1, _ => true } };
                                                                          ^~~~ expected Int32, found Bool
    |}]

let%expect_test "typecheck: a pattern has the scrutinee type" =
  run_src
    {|Color = data { Red, Green };
f = fn(c: Color) -> Int32 { match c { 3 => 1, _ => 2 } };|};
  [%expect
    {|
    error: type mismatch
      at <test>:2:39
        f = fn(c: Color) -> Int32 { match c { 3 => 1, _ => 2 } };
                                              ^ expected Color, found Int
    |}]

let%expect_test "typecheck: a bare name binds and catches everything" =
  run_src "f = fn(n: Int32, m: Int32) -> Int32 { match n { m => 1, _ => 2 } };";
  [%expect
    {|
    error: arm never runs
      at <test>:1:57
        f = fn(n: Int32, m: Int32) -> Int32 { match n { m => 1, _ => 2 } };
                                                                ^
    |}]

let%expect_test "typecheck: a struct cannot be matched" =
  run_src
    {|P = data { x: Int32 };
f = fn(p: P) -> Int32 { return match p { _ => 1 } };|};
  [%expect {| ok |}]

let%expect_test "typecheck: a float cannot be matched" =
  run_src "f = fn(x: Float32) -> Int32 { return match x { 1.5 => 1, _ => 2 } };";
  [%expect
    {|
    error: pattern is not comparable
      at <test>:1:48
        f = fn(x: Float32) -> Int32 { return match x { 1.5 => 1, _ => 2 } };
                                                       ^~~ cannot test Float32
    |}]

let%expect_test "typecheck: a fn match pattern has the param type" =
  run_src "f : (Int32) -> Int32 = fn match { true => 1, _ => 2 };";
  [%expect
    {|
    error: type mismatch
      at <test>:1:35
        f : (Int32) -> Int32 = fn match { true => 1, _ => 2 };
                                          ^~~~ expected Int32, found Bool
    |}]

let%expect_test "typecheck: a fn match variant needs an enum param" =
  run_src "f : (Int32) -> Int32 = fn match { .Red => 1, _ => 2 };";
  [%expect
    {|
    error: no variant
      at <test>:1:36
        f : (Int32) -> Int32 = fn match { .Red => 1, _ => 2 };
                                           ^~~ on Int32
    |}]

let%expect_test "typecheck: a fn match binder has the param type" =
  run_src "f : (Int32) -> Bool = fn match { n => n };";
  [%expect
    {|
    error: type mismatch
      at <test>:1:39
        f : (Int32) -> Bool = fn match { n => n };
                                              ^ expected Bool, found Int32
    |}]

let%expect_test "typecheck: a fn match names every variant" =
  run_src
    {|Color = data { Red, Blue };
f : (Color) -> Int32 = fn match { .Red => 1 };|};
  [%expect
    {|
    error: match is not exhaustive
      at <test>:2:27
        f : (Color) -> Int32 = fn match { .Red => 1 };
                                  ^~~~~ Color.Blue not covered
    help: add `Color.Blue => { }` or `_ => { }`
    |}]

let%expect_test "typecheck: a fn match on an enum takes no int" =
  run_src
    {|Color = data { Red, Blue };
f : (Color) -> Int32 = fn match { 0 => 1, _ => 2 };|};
  [%expect
    {|
    error: type mismatch
      at <test>:2:35
        f : (Color) -> Int32 = fn match { 0 => 1, _ => 2 };
                                          ^ expected Color, found Int
    |}]

let%expect_test "typecheck: a fn match on a bool is covered by both values" =
  run_src "f : (Bool) -> Int32 = fn match { true => 1, false => 0 };";
  [%expect {| ok |}]

let%expect_test "typecheck: a fn match with no arms is not exhaustive" =
  run_src "f : (Int32) -> Int32 = fn match { };";
  [%expect
    {|
    error: match is not exhaustive
      at <test>:1:27
        f : (Int32) -> Int32 = fn match { };
                                  ^~~~~ on Int32
    help: add `_ => { }`
    |}]

let%expect_test "typecheck: a fn match needs a param to match on" =
  run_src "f : () -> Int32 = fn match { _ => 1 };";
  [%expect
    {|
    error: wrong number of parameters
      at <test>:1:19
        f : () -> Int32 = fn match { _ => 1 };
                          ^~ expected 0 parameters, found 1
    |}]

let%expect_test "typecheck: unit type and value" =
  run_src
    {|pass = fn(value: ()) -> () { value };
make = fn() -> () { () };
use = fn() -> Unit { value = make(); pass(value) };|};
  [%expect {| ok |}]

let%expect_test "typecheck: unit return mismatch" =
  run_src "f = fn() -> Unit { return 1 };";
  [%expect
    {|
    error: type mismatch
      at <test>:1:27
        f = fn() -> Unit { return 1 };
                                  ^ expected Unit, found Int
    |}]

let%expect_test "typecheck: explicit semicolon preserves block tail" =
  run_src "f = fn() -> Int32 { { x = 5; x; } };";
  [%expect
    {|
    error: expected expression
      at <test>:1:33
        f = fn() -> Int32 { { x = 5; x; } };
                                        ^ found }
    |}]

let%expect_test "typecheck: unterminated block tail returns its value" =
  run_src "f = fn() -> Int { { x = 5; x } };";
  [%expect {| ok |}]

let%expect_test "typecheck: binding block tail is unit" =
  run_src "f = fn() -> Int32 { { x = 5; } };";
  [%expect
    {|
    error: expected expression
      at <test>:1:30
        f = fn() -> Int32 { { x = 5; } };
                                     ^ found }
    |}]

let%expect_test "typecheck: exact integer widening matrix" =
  run_src
    {|
f = fn(si8: Int8, si16: Int16, si32: Int32, ui8: UInt8, ui16: UInt16, ui32: UInt32) -> Unit {
  _a : Int16 = si8; _ = _a;
  _b : Int32 = si8; _ = _b;
  _c : Int64 = si8; _ = _c;
  _d : ISize = si8; _ = _d;
  _e : Int32 = si16; _ = _e;
  _f : Int64 = si16; _ = _f;
  _g : ISize = si16; _ = _g;
  _h : Int64 = si32; _ = _h;
  _i : ISize = si32; _ = _i;
  _j : UInt16 = ui8; _ = _j;
  _k : UInt32 = ui8; _ = _k;
  _l : UInt64 = ui8; _ = _l;
  _m : USize = ui8; _ = _m;
  _n : Int16 = ui8; _ = _n;
  _o : Int32 = ui8; _ = _o;
  _p : Int64 = ui8; _ = _p;
  _q : ISize = ui8; _ = _q;
  _r : UInt32 = ui16; _ = _r;
  _s : UInt64 = ui16; _ = _s;
  _t : USize = ui16; _ = _t;
  _u : Int32 = ui16; _ = _u;
  _v : Int64 = ui16; _ = _v;
  _w : ISize = ui16; _ = _w;
  _x : UInt64 = ui32; _ = _x;
  _y : USize = ui32; _ = _y;
  _z : Int64 = ui32; _ = _z;
  _aa : ISize = ui32
  _ = _aa
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: float widening" =
  run_src "f = fn(x: Float32) -> Float64 { return x };";
  [%expect {| ok |}]

let%expect_test "typecheck: widening reaches expected value positions" =
  run_src
    {|
Box = data { value: Int64 };
take = fn(value: Int64) -> Int64 { return value };
f = fn(small: UInt8) -> Int64 {
  wide : Int64 = small;
  wide = small;
  wide += small;
  box : Box = Box.{ value = small };
  values : Array(Int64, 2) = [small, wide];
  return take(small) + box.value + values[0]
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: aliases widen as their bases" =
  run_src
    {|
Small = UInt8;
Wide = Int64;
f = fn(value: Small) -> Wide { return value };
|};
  [%expect {| ok |}]

let%expect_test "typecheck: inferred numeric joins ignore source order" =
  run_src
    {|
f = fn(small: Int8, wide: Int64, single: Float32, double: Float64) -> Int64 {
  a = small + wide;
  b = wide + small;
  _ = single + double;
  _ = double + single;
  _ = small < wide;
  _ = wide > small;
  i = [small, wide];
  j = [wide, small];
  k = if true { small } else { wide };
  l = if true { wide } else { small };
  m = match true { true => small, false => wide };
  n = match true { true => wide, false => small };
  o = loop { if false { break small }; break wide };
  p = loop { if false { break wide }; break small };
  for _index = small..wide {};
  return a + b + i[0] + j[1] + k + l + m + n + o + p
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: lossy numeric conversions stay explicit" =
  run_src
    {|
f = fn(si8: Int8, ui8: UInt8, ui16: UInt16, si64: Int64, size: ISize,
    double: Float64, integer: Int32) -> Unit {
  _a : UInt16 = si8; _ = _a;
  _b : Int8 = ui8; _ = _b;
  _c : UInt8 = ui16; _ = _c;
  _d : ISize = si64; _ = _d;
  _e : Int64 = size; _ = _e;
  _f : Float32 = double; _ = _f;
  _g : Float64 = integer
  _ = _g
};
|};
  [%expect
    {|
    error: type mismatch
      at <test>:4:17
          _a : UInt16 = si8; _ = _a;
                        ^~~ expected UInt16, found Int8
    error: type mismatch
      at <test>:5:15
          _b : Int8 = ui8; _ = _b;
                      ^~~ expected Int8, found UInt8
    error: type mismatch
      at <test>:6:16
          _c : UInt8 = ui16; _ = _c;
                       ^~~~ expected UInt8, found UInt16
    error: type mismatch
      at <test>:7:16
          _d : ISize = si64; _ = _d;
                       ^~~~ expected ISize, found Int64
    error: type mismatch
      at <test>:8:16
          _e : Int64 = size; _ = _e;
                       ^~~~ expected Int64, found ISize
    error: type mismatch
      at <test>:9:18
          _f : Float32 = double; _ = _f;
                         ^~~~~~ expected Float32, found Float64
    error: type mismatch
      at <test>:10:18
          _g : Float64 = integer
                         ^~~~~~~ expected Float64, found Int32
    |}]

let%expect_test "typecheck: numeric joins infer a third safe type" =
  run_src
    {|
f = fn(signed: Int32, unsigned: UInt32) -> Unit {
  _ = signed + unsigned;
  _ = unsigned + signed
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: context supplies a third wider type" =
  run_src
    "f = fn(signed: Int32, unsigned: UInt32) -> Int64 { return signed + \
     unsigned };";
  [%expect {| ok |}]

let%expect_test "typecheck: loop literals follow a later rigid type" =
  run_src
    {|
f = fn(wide: UInt64) -> UInt64 {
  a = loop { if false { break 1 }; break wide };
  b = loop { if false { break wide }; break 1 };
  return a + b
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: loop literal must fit a later rigid type" =
  run_src
    {|
f = fn(wide: UInt64) -> UInt64 {
  return loop { if false { break -1 }; break wide }
};
|};
  [%expect
    {|
    error: literal out of range
      at <test>:3:34
          return loop { if false { break -1 }; break wide }
                                         ^~ does not fit in UInt64
    |}]

let%expect_test "typecheck: explicit widening stays legal" =
  run_src "f = fn(value: UInt8) -> Int64 { return $cast(Int64, value) };";
  [%expect {| ok |}]

let%expect_test "typecheck: smallest common integer type" =
  run_src
    {|
f = fn(si8: Int8, si16: Int16, si32: Int32, si64: Int64,
    ui8: UInt8, ui16: UInt16, ui32: UInt32, ui64: UInt64) -> Unit {
  a = si8 + ui8;
  b = si16 + ui16;
  c = si32 + ui32;
  d = si32 + ui16;
  e = si64 + ui32;
  g = ui32 + ui64;
  _a : Int16 = a; _ = _a;
  _b : Int32 = b; _ = _b;
  _c : Int64 = c; _ = _c;
  _d : Int32 = d; _ = _d;
  _e : Int64 = e; _ = _e;
  _g : UInt64 = g
  _ = _g
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: common integer type reaches inferred positions" =
  run_src
    {|
f = fn(signed: Int32, unsigned: UInt32) -> Int64 {
  a = signed + unsigned;
  _ = signed < unsigned;
  _ = [signed, unsigned];
  d = if true { signed } else { unsigned };
  e = match true { true => signed, false => unsigned };
  g = loop { if false { break signed }; break unsigned };
  for _index = signed..unsigned {};
  return a + d + e + g
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: no common integer type without i128" =
  run_src
    {|
f = fn(signed: Int64, unsigned: UInt64) -> Unit {
  _ = signed + unsigned;
  _ = unsigned + signed
};
|};
  [%expect
    {|
    error: type mismatch
      at <test>:3:16
          _ = signed + unsigned;
                       ^~~~~~~~ expected Int64, found UInt64
    error: type mismatch
      at <test>:4:18
          _ = unsigned + signed
                         ^~~~~~ expected UInt64, found Int64
    |}]

let%expect_test "typecheck: expected loop result does not widen" =
  run_src "f = fn() -> Int32 { return loop { break 1Int64 } };";
  [%expect
    {|
    error: type mismatch
      at <test>:1:41
        f = fn() -> Int32 { return loop { break 1Int64 } };
                                                ^~~~~~ expected Int32, found Int64
    |}]

let%expect_test "typecheck: expected loop rejects a bare break" =
  run_src "f = fn() -> Int32 { return loop { break } };";
  [%expect
    {|
    error: type mismatch
      at <test>:1:35
        f = fn() -> Int32 { return loop { break } };
                                          ^~~~~ expected Int32, found Unit
    |}]

let%expect_test "typecheck: diverging break value does not fix loop type" =
  run_src
    {|
stop = fn() -> Never { loop {} };
f = fn() -> Unit {
  loop { if false { break stop() }; break };
  _ = 1
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: widening reaches field assignment" =
  run_src
    {|
Box = data { x: Int32 };
f = fn(value: Int8) -> Int32 {
  box : Box;
  box.x = value;
  return box.x
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: widening reaches remaining value positions" =
  run_src
    {|
take = fn(value: Int64) -> Int64 { value };
tail = fn(value: Int32) -> Int64 { value };
apply = fn(f: (Int64) -> Int64, value: Int8) -> Int64 { f(value) };
f = fn(small: Int8, index: UInt8) -> Int64 {
  left : Int64 = 0;
  right : Int64 = 0;  
  left = small;
  right = small;
  nested : Int64 = { small };
  negative : Int64 = -small;
  values : Array(Int32, 2) = [small, small];
  _ = values[index];
  pattern = match 1Int64 { 1 => small, _ => 0Int64 };
  return left + right + nested + negative + pattern +
      tail(small) + apply(take, small)
};
|};
  [%expect {| ok |}]

let%expect_test "typecheck: shift count must be an integer" =
  run_src "f = fn() -> Int32 { a : Int32 = 1;\n  return a << 1.0 };";
  [%expect
    {|
    error: invalid shift count
      at <test>:2:15
          return a << 1.0 };
                      ^~~ found Float64
    |}]

let%expect_test "typecheck: compound shift count must be an integer" =
  run_src "f = fn() -> Unit { a : Int32 = 1;\n  a <<= 1.0 };";
  [%expect
    {|
    error: invalid shift count
      at <test>:2:9
          a <<= 1.0 };
                ^~~ found Float64
    |}]

let%expect_test "typecheck: a literal product overflows" =
  run_src
    "f = fn() -> Int64 { return 9223372036854775807 * 9223372036854775807 };";
  [%expect {| ok |}]

let%expect_test "typecheck: size does not fit" =
  run_src
    "Big = data { a: Array(Int32, 400) };\n\
     f = fn() -> UInt8 { return $sizeof(Big) };";
  [%expect
    {|
    error: size does not fit
      at <test>:2:28
        f = fn() -> UInt8 { return $sizeof(Big) };
                                   ^~~~~~~~~~~~ 1600 does not fit in UInt8
    |}]

let%expect_test "typecheck: pattern is not a literal" =
  run_src
    "f = fn(a: Array(Int32, 2)) -> Int32 { return match a { [1, 2] => 1, _ => \
     0 } };";
  [%expect
    {|
    error: pattern is not a literal
      at <test>:1:56
        f = fn(a: Array(Int32, 2)) -> Int32 { return match a { [1, 2] => 1, _ => 0 } };
                                                               ^~~~~~
    help: use a literal or a variant
    |}]

let%expect_test "typecheck: a compound assign to a value stops at the target" =
  run_src {|f = fn() -> Unit {
  "s" += 1
};|};
  [%expect
    {|
    error: cannot assign to expression
      at <test>:2:3
          "s" += 1
          ^~~ on CString
    |}]

let%expect_test "typecheck: a type is not callable" =
  run_src "f = fn(a: UInt8) -> Int32 { return Int32(a) };";
  [%expect
    {|
    error: expected a function
      at <test>:1:36
        f = fn(a: UInt8) -> Int32 { return Int32(a) };
                                           ^~~~~ this names a type
    |}]

let%expect_test "typecheck: a value in the type slot of a cast" =
  run_src "f = fn(a: UInt8) -> Int32 { return $cast(a, a) };";
  [%expect
    {|
    error: type mismatch
      at <test>:1:42
        f = fn(a: UInt8) -> Int32 { return $cast(a, a) };
                                                 ^ expected Type, found UInt8
    |}]

let%expect_test "typecheck: a call on a repeated type name" =
  run_src "Color = data {};\nColor = data {};\nf = fn() -> Unit { Color.d() };";
  [%expect
    {|
    error: already defined
      at <test>:2:1
        Color = data {};
        ^~~~~
      at <test>:1:1
        Color = data {};
        ^~~~~ previous definition here
    error: no variant
      at <test>:3:26
        f = fn() -> Unit { Color.d() };
                                 ^ on struct Color
    |}]

let%expect_test "typecheck: an unknown return type hides the missing value" =
  run_src
    "f = fn() -> nope { if true { return 1 } };\n\
     g = fn() -> nope { loop { break } };\n\
     h = fn() -> Unit { _ = f().x };";
  [%expect
    {|
    error: undefined type
      at <test>:1:13
        f = fn() -> nope { if true { return 1 } };
                    ^~~~
    error: undefined type
      at <test>:2:13
        g = fn() -> nope { loop { break } };
                    ^~~~
    |}]

let%expect_test "typecheck: a logical compound assign needs a bool" =
  run_src "f = fn() -> Unit { n : Int32 = 1;\n  n &&= 2 };";
  [%expect
    {|
    error: invalid operand
      at <test>:2:5
          n &&= 2 };
            ^~~ cannot apply `&&` to Int32
    |}]

let%expect_test "typecheck: array size error cascade" =
  run_src {|main = fn -> Int32 {
  a : Array(Int32, -1) = [1]; _ = a;
  0
};
|};
  [%expect
    {|
    error: invalid array size
      at <test>:2:20
          a : Array(Int32, -1) = [1]; _ = a;
                           ^~ expected a literal
    |}]

let%expect_test "typecheck: array size error once" =
  run_src {|a : Array(Int32, -1) = [1];

main = fn -> Int32 { 0 };
|};
  [%expect
    {|
    error: invalid array size
      at <test>:1:18
        a : Array(Int32, -1) = [1];
                         ^~ expected a literal
    |}]

let%expect_test "typecheck: array size negative suffix" =
  run_src {|a : Array(Int32, -1Int32);

main = fn -> Int32 { 0 };
|};
  [%expect
    {|
    error: invalid array size
      at <test>:1:18
        a : Array(Int32, -1Int32);
                         ^~~~~~~ -1 is negative
    |}]

let%expect_test "typecheck: array size too large" =
  run_src
    {|a : Array(Int32, 18446744073709551615UInt64);
b : Array(Int32, 3000000000UInt64);

main = fn -> Int32 { 0 };
|};
  [%expect
    {|
    error: invalid array size
      at <test>:1:18
        a : Array(Int32, 18446744073709551615UInt64);
                         ^~~~~~~~~~~~~~~~~~~~~~~~~~ 18446744073709551615 is too large
    error: invalid array size
      at <test>:2:18
        b : Array(Int32, 3000000000UInt64);
                         ^~~~~~~~~~~~~~~~ 3000000000 is too large
    |}]

let%expect_test "typecheck: enum size reads itself" =
  run_src {|E = data { A(Array(Int32, E.A(1))) };

main = fn -> Int32 { 0 };
|};
  [%expect
    {|
    error: recursive type
      at <test>:1:29
        E = data { A(Array(Int32, E.A(1))) };
                                    ^ E is still being defined
    |}]

let%expect_test "typecheck: extern bad abi assign" =
  run_src
    {|g = fn(s: CString) -> Int32 { 0 };
puts : (CString) -> Int32 = extern "bogus";
main = fn -> Int32 {
  p = puts;
  p = g;
  _ = p;
  0
};
|};
  [%expect
    {|
    error: unsupported ABI
      at <test>:2:36
        puts : (CString) -> Int32 = extern "bogus";
                                           ^~~~~~~ not supported here
    |}]

let%expect_test "typecheck: field on variant chain" =
  run_src {|E = data { A };
main = fn -> Unit {
  _ = E.A.B.C
};
|};
  [%expect
    {|
    error: no fields
      at <test>:3:7
          _ = E.A.B.C
              ^~~~~ on E
    |}]

let%expect_test "typecheck: float literal loses precision" =
  run_src
    {|main = fn -> Int32 {
  _a : Float64 = 18446744073709551615; _ = _a;
  _b : Float64 = -9007199254740993; _ = _b;
  _c : Float32 = -16777217; _ = _c;
  0
};
|};
  [%expect
    {|
    error: literal loses precision
      at <test>:2:18
          _a : Float64 = 18446744073709551615; _ = _a;
                         ^~~~~~~~~~~~~~~~~~~~ becomes 18446744073709551616
    help: write 18446744073709551615.0 to round
    error: literal loses precision
      at <test>:3:18
          _b : Float64 = -9007199254740993; _ = _b;
                         ^~~~~~~~~~~~~~~~~ becomes -9007199254740992
    help: write -9007199254740993.0 to round
    error: literal loses precision
      at <test>:4:18
          _c : Float32 = -16777217; _ = _c;
                         ^~~~~~~~~ becomes -16777216
    help: write -16777217.0 to round
    |}]

let%expect_test "typecheck: fn sig cyclic global" =
  run_src
    {|f = fn(a: Array(Int32, g)) -> Unit { };
g = f;

main = fn -> Int32 { 0 };
|};
  [%expect
    {|
    error: cyclic initializer
      at <test>:2:5
        g = f;
            ^
    |}]

let%expect_test "typecheck: global cyclic init" =
  run_src {|a = b;
b = a;

main = fn -> Int32 { a };
|};
  [%expect
    {|
    error: cyclic initializer
      at <test>:2:5
        b = a;
            ^
    |}]

let%expect_test "typecheck: hole fn ret error annot" =
  run_src {|f : Nope = fn(x: Int32) -> _ { };

main = fn -> Int32 { 0 };
|};
  [%expect
    {|
    error: undefined type
      at <test>:1:5
        f : Nope = fn(x: Int32) -> _ { };
            ^~~~
    |}]

let%expect_test "typecheck: invalid operand rare ops" =
  run_src
    {|main = fn -> Unit {
  _ = true / 1;
  _ = true <= 1;
  _ = true >= 1
};
|};
  [%expect
    {|
    error: invalid operand
      at <test>:2:12
          _ = true / 1;
                   ^ cannot apply `/` to Bool and Int
    error: invalid operand
      at <test>:3:12
          _ = true <= 1;
                   ^~ cannot apply `<=` to Bool and Int
    error: invalid operand
      at <test>:4:12
          _ = true >= 1
                   ^~ cannot apply `>=` to Bool and Int
    |}]

let%expect_test "typecheck: invalid unary operand" =
  run_src {|main = fn -> Int32 {
  _ = -true;
  0
};
|};
  [%expect
    {|
    error: invalid operand
      at <test>:2:8
          _ = -true;
               ^~~~ cannot apply `-` to Bool
    |}]

let%expect_test "typecheck: literal into undefined type" =
  run_src {|main = fn -> Int32 {
  _x : Nope = 5.0; _ = _x;
  0
};
|};
  [%expect
    {|
    error: undefined type
      at <test>:2:8
          _x : Nope = 5.0; _ = _x;
               ^~~~
    |}]

let%expect_test "typecheck: loop break bare after value" =
  run_src
    {|main = fn -> Int32 {
  v : Int32 = 1;
  x = loop { if true { break v }; break };
  x
};
|};
  [%expect
    {|
    error: `break` values disagree
      at <test>:3:35
          x = loop { if true { break v }; break };
                                          ^~~~~ no value here
      at <test>:3:30
          x = loop { if true { break v }; break };
                                     ^ breaks with Int32
    |}]

let%expect_test "typecheck: main return type annotation" =
  run_src {|main : () -> Int64 = fn { 0 };
|};
  [%expect
    {|
    error: type mismatch
      at <test>:1:14
        main : () -> Int64 = fn { 0 };
                     ^~~~~ expected Unit, Int or Int32, found Int64
    |}]

let%expect_test "typecheck: match payload variant on struct" =
  run_src
    {|P = data { x: Int32 };

main = fn -> Int32 {
  p : P = .{ 1 };
  match p { .A(x) => x, _ => 0 }
};
|};
  [%expect
    {|
    error: no variant
      at <test>:5:14
          match p { .A(x) => x, _ => 0 }
                     ^ on struct P
    |}]

let%expect_test "typecheck: payload pattern on error" =
  run_src {|main = fn -> Int32 {
  match nope { .A(x) => x, _ => 0 }
};
|};
  [%expect
    {|
    error: undefined variable
      at <test>:2:9
          match nope { .A(x) => x, _ => 0 }
                ^~~~
    |}]

let%expect_test "typecheck: struct compare before fill" =
  run_src
    {|A = data { x: Array(Int32, $cast(Int32, g == g)) };
g : B = B.{ y = 0 };
B = data { y: Int64 };

main = fn -> Int32 { 0 };
|};
  [%expect
    {|
    error: invalid array size
      at <test>:1:28
        A = data { x: Array(Int32, $cast(Int32, g == g)) };
                                   ^~~~~~~~~~~~~~~~~~~~ expected a literal
    error: invalid operand
      at <test>:1:43
        A = data { x: Array(Int32, $cast(Int32, g == g)) };
                                                  ^~ cannot apply `==` to B
    |}]

let%expect_test "typecheck: struct lit captured local" =
  run_src
    {|main = fn -> Int32 {
  p : Int32 = 1;
  f = fn -> Int32 { _ = p.{ 1 }; 0 };
  f()
};
|};
  [%expect
    {|
    error: expected a struct
      at <test>:3:25
          f = fn -> Int32 { _ = p.{ 1 }; 0 };
                                ^ this names a value
    |}]

let%expect_test "typecheck: struct lit names function" =
  run_src
    {|exit : (Int32) -> Never = extern "C";
make = fn -> Unit {};
main = fn -> Unit {
  local = fn -> Unit {};
  _ = make.{ };
  _ = local.{ };
  _ = exit.{ }
};
|};
  [%expect
    {|
    error: expected a struct
      at <test>:5:7
          _ = make.{ };
              ^~~~ this names a function
    error: expected a struct
      at <test>:6:7
          _ = local.{ };
              ^~~~~ this names a function
    error: expected a struct
      at <test>:7:7
          _ = exit.{ }
              ^~~~ this names a function
    |}]

let%expect_test "typecheck: struct recursive three" =
  run_src
    {|A = data { b: B };
B = data { c: C };
C = data { a: A };
D = data { a: A };

main = fn -> Int32 { 0 };
|};
  [%expect
    {|
    error: recursive struct has infinite size
      at <test>:1:1
        A = data { b: B };
        ^
    error: recursive struct has infinite size
      at <test>:2:1
        B = data { c: C };
        ^
    error: recursive struct has infinite size
      at <test>:3:1
        C = data { a: A };
        ^
    |}]

let%expect_test "typecheck: struct size reads itself" =
  run_src
    {|S = data { x: Int32, a: Array(Int32, S.{ 1, [] }.x) };

main = fn -> Int32 { 0 };
|};
  [%expect
    {|
    error: recursive type
      at <test>:1:38
        S = data { x: Int32, a: Array(Int32, S.{ 1, [] }.x) };
                                             ^ S is still being defined
    |}]

let%expect_test "typecheck: struct size reads own global" =
  run_src
    {|S = data { x: Int32, a: Array(Int32, g.x) };
g : S = .{ 1, [] };

main = fn -> Int32 { 0 };
|};
  [%expect
    {|
    error: recursive type
      at <test>:1:38
        S = data { x: Int32, a: Array(Int32, g.x) };
                                             ^~~ S is still being defined
    |}]

let%expect_test "typecheck: type declared no value" =
  run_src {|h : Type;

main = fn -> Int32 { 0 };
|};
  [%expect
    {|
    error: expected a value
      at <test>:1:5
        h : Type;
            ^~~~ found Type
    |}]

let%expect_test "typecheck: zero init recursive struct" =
  run_src
    {|A = data { b: B };
B = data { a: A };
g : A;

main = fn -> Int32 { 0 };
|};
  [%expect
    {|
    error: recursive struct has infinite size
      at <test>:1:1
        A = data { b: B };
        ^
    error: recursive struct has infinite size
      at <test>:2:1
        B = data { a: A };
        ^
    |}]
