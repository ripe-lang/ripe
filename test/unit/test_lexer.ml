(* SPDX-License-Identifier: Apache-2.0 *)

open Dump

let%expect_test "lexer: string is one token" =
  dump_tokens {|"hello"|};
  [%expect {|
    STRING hello
    SEMI
    EOF
    |}]

let%expect_test "lexer: empty string" =
  dump_tokens {|""|};
  [%expect {|
    STRING
    SEMI
    EOF
    |}]

let%expect_test "lexer: braces are literal in a string" =
  dump_tokens {|"a{x}b"|};
  [%expect {|
    STRING a{x}b
    SEMI
    EOF
    |}]

let%expect_test "lexer: escape sequences" =
  dump_tokens {|"a\nb\rc\td\\e\""|};
  [%expect {|
    STRING a\nb\rc\td\\e\"
    SEMI
    EOF
    |}]

let%expect_test "lexer: line comment stripped to end of line" =
  dump_tokens "x // trailing comment\ny\n";
  [%expect {|
    IDENT x
    SEMI
    IDENT y
    SEMI
    EOF
    |}]

let%expect_test "lexer: comment only line" =
  dump_tokens "// just a comment\nx\n";
  [%expect {|
    IDENT x
    SEMI
    EOF
    |}]

let%expect_test "lexer: block comment stripped" =
  dump_tokens "x /* inline */ y\n";
  [%expect {|
    IDENT x
    IDENT y
    SEMI
    EOF
    |}]

let%expect_test "lexer: multiline block comment stripped" =
  dump_tokens "x /* one\ntwo */ y\n";
  [%expect {|
    IDENT x
    SEMI
    IDENT y
    SEMI
    EOF
    |}]

let%expect_test "lexer: nested block comment stripped" =
  dump_tokens "x /* a /* b */ c */ y\n";
  [%expect {|
    IDENT x
    IDENT y
    SEMI
    EOF
    |}]

let%expect_test "lexer: unterminated block comment errors" =
  dump_tokens "x /* Never closes\n";
  [%expect
    {|
    IDENT x
    SEMI
    ERROR
    EOF
    error unterminated block comment
    |}]

let%expect_test "lexer: operators and compound assignment" =
  dump_tokens
    "+ - * / % += -= *= /= %= &= |= ^= <<= >>= == != < > <= >= << >> && || & | \
     ~ ^ !";
  [%expect
    {|
    +
    -
    *
    /
    %
    +=
    -=
    *=
    /=
    %=
    &=
    |=
    ^=
    <<=
    >>=
    ==
    !=
    <
    >
    <=
    >=
    <<
    >>
    &&
    ||
    &
    |
    ~
    ^
    !
    EOF
    |}]

let%expect_test "lexer: punctuation" =
  dump_tokens "( ) { } [ ] , : . .. ..= ;";
  [%expect
    {|
    (
    )
    {
    }
    [
    ]
    ,
    :
    .
    ..
    ..=
    SEMI
    EOF
    |}]

let%expect_test "lexer: keyword versus identifier" =
  dump_tokens "for forth\n";
  [%expect {|
    KW for
    IDENT forth
    SEMI
    EOF
    |}]

let%expect_test "lexer: all keywords" =
  dump_tokens
    {|return if else while for true false break continue extern data fn
loop
|};
  [%expect
    {|
    KW return
    KW if
    KW else
    KW while
    KW for
    KW true
    KW false
    KW break
    KW continue
    KW extern
    KW data
    KW fn
    KW loop
    EOF
    |}]

let%expect_test "lexer: i64 max literal" =
  dump_tokens "9223372036854775807\n";
  [%expect {|
    INT 9223372036854775807
    SEMI
    EOF
    |}]

let%expect_test "lexer: u64 max literal" =
  dump_tokens "18446744073709551615\n";
  [%expect {|
    INT -1
    SEMI
    EOF
    |}]

let%expect_test "lexer: literal above u64 is an error" =
  dump_tokens "99999999999999999999999\n";
  [%expect {|
    ERROR
    EOF
    error literal out of range
    |}]

let%expect_test "lexer: float literal" =
  dump_tokens "3.14\n";
  [%expect {|
    FLOAT 3.14
    SEMI
    EOF
    |}]

let%expect_test "lexer: hex literal" =
  dump_tokens "0xff\n";
  [%expect {|
    INT 255
    SEMI
    EOF
    |}]

let%expect_test "lexer: binary literal" =
  dump_tokens "0b1010\n";
  [%expect {|
    INT 10
    SEMI
    EOF
    |}]

let%expect_test "lexer: octal literal" =
  dump_tokens "0o17\n";
  [%expect {|
    INT 15
    SEMI
    EOF
    |}]

let%expect_test "lexer: uppercase base prefix" =
  dump_tokens "0XFF\n";
  [%expect {|
    INT 255
    SEMI
    EOF
    |}]

let%expect_test "lexer: hex arithmetic" =
  dump_tokens "0xff + 0b1\n";
  [%expect {|
    INT 255
    +
    INT 1
    SEMI
    EOF
    |}]

let%expect_test "lexer: exponent floats" =
  dump_tokens "1.5e3 1e3 1.5E3 2.0e-2\n";
  [%expect
    {|
    FLOAT 1500.
    FLOAT 1000.
    FLOAT 1500.
    FLOAT 0.02
    SEMI
    EOF
    |}]

let%expect_test "lexer: malformed hex is an error" =
  dump_tokens "0xg\n";
  [%expect {|
    ERROR
    EOF
    error invalid number literal
    |}]

let%expect_test "lexer: malformed binary is an error" =
  dump_tokens "0b12\n";
  [%expect {|
    ERROR
    EOF
    error invalid number literal
    |}]

let%expect_test "lexer: hex above u64 is an error" =
  dump_tokens "0xfffffffffffffffff\n";
  [%expect {|
    ERROR
    EOF
    error literal out of range
    |}]

let%expect_test "lexer: CRLF newline is whitespace" =
  dump_tokens "x\r\ny\r\n";
  [%expect {|
    IDENT x
    SEMI
    IDENT y
    SEMI
    EOF
    |}]

let%expect_test "lexer: unterminated string yields an error token" =
  dump_tokens {|"abc|};
  [%expect {|
    ERROR
    EOF
    error unterminated string
    |}]

let%expect_test "lexer: a backslash at the end of an unterminated string" =
  dump_tokens {|"abc\|};
  [%expect {|
    ERROR
    EOF
    error unterminated string
    |}]

let%expect_test "lexer: unknown escape is an error" =
  dump_tokens {|"a\qb"|};
  [%expect {|
    STRING ab
    SEMI
    EOF
    error unknown escape
    |}]

let%expect_test "lexer: every unknown escape in a string is an error" =
  dump_tokens {|"a\qb\zc"|};
  [%expect
    {|
    STRING abc
    SEMI
    EOF
    error unknown escape
    error unknown escape
    |}]

let%expect_test "lexer: unexpected character is an error" =
  dump_tokens "`\n";
  [%expect {|
    ERROR
    EOF
    error unexpected character
    |}]

let%expect_test "lexer: char literal is one code point" =
  dump_tokens "'A'\n";
  [%expect {|
    'A'
    SEMI
    EOF
    |}]

let%expect_test "lexer: char escapes" =
  dump_tokens {|'\0' '\n' '\r' '\t' '\\' '\''|};
  [%expect
    {|
    '\0'
    '\n'
    '\r'
    '\t'
    '\\'
    '\''
    SEMI
    EOF
    |}]

let%expect_test "lexer: multibyte char literals decode to a scalar" =
  dump_tokens "'\xc3\xa9' '\xf0\x9f\x98\x80'\n";
  [%expect {|
    'é'
    '😀'
    SEMI
    EOF
    |}]

let%expect_test "lexer: max scalar U+10FFFF" =
  dump_tokens "'\xf4\x8f\xbf\xbf'\n";
  [%expect {|
    '􏿿'
    SEMI
    EOF
    |}]

let%expect_test "lexer: empty char literal is an error" =
  dump_tokens "''\n";
  [%expect {|
    ERROR
    EOF
    error empty char literal
    |}]

let%expect_test "lexer: two chars in a literal is an error" =
  dump_tokens "'ab'\n";
  [%expect {|
    ERROR
    EOF
    error more than one char
    |}]

let%expect_test "lexer: two scalars in a literal is an error" =
  dump_tokens "'\xf0\x9f\x98\x80\xf0\x9f\x98\x80'\n";
  [%expect {|
    ERROR
    EOF
    error more than one char
    |}]

let%expect_test "lexer: unknown char escape is an error" =
  dump_tokens {|'\q'|};
  [%expect {|
    ERROR
    EOF
    error unknown escape: '\q'
    |}]

let%expect_test "lexer: unterminated char literal is an error" =
  dump_tokens "'1\n";
  [%expect {|
    ERROR
    EOF
    error unterminated char literal
    |}]

let%expect_test "lexer: an unterminated char literal stops before a closer" =
  dump_tokens "('1)";
  [%expect
    {|
    (
    ERROR
    )
    SEMI
    EOF
    error unterminated char literal
    |}]

let%expect_test "lexer: leading UTF 8 BOM is ignored" =
  dump_tokens "\xEF\xBB\xBFfn main() {}\n";
  [%expect
    {|
    KW fn
    IDENT main
    (
    )
    {
    }
    SEMI
    EOF
    |}]

let%expect_test "lexer: digit separators" =
  dump_tokens
    "1_000_000 1000_000 0xff_ff 0b1010_1010 0o1_7 1_000.000_1 1.5e1_0 2_5_5UInt8\n";
  [%expect
    {|
    INT 1000000
    INT 1000000
    INT 65535
    INT 170
    INT 15
    FLOAT 1000.0001
    FLOAT 15000000000.
    INT 255UInt8
    SEMI
    EOF
    |}]

let%expect_test "lexer: separators anywhere after the first digit" =
  dump_tokens "1_0__0_ 1_UInt8\n";
  [%expect {|
    INT 100
    INT 1UInt8
    SEMI
    EOF
    |}]

let%expect_test "lexer: separator right after a base prefix" =
  dump_tokens "0x_ff\n";
  [%expect {|
    ERROR
    EOF
    error invalid number literal
    |}]

let%expect_test "lexer: a leading separator is a name" =
  dump_tokens "_1000\n";
  [%expect {|
    IDENT _1000
    SEMI
    EOF
    |}]

let%expect_test "lexer: every suffix in decimal form" =
  dump_tokens
    "7Int8 7Int16 7Int32 7Int64 7ISize 7UInt8 7UInt16 7UInt32 7UInt64 7USize\n";
  [%expect
    {|
    INT 7Int8
    INT 7Int16
    INT 7Int32
    INT 7Int64
    INT 7ISize
    INT 7UInt8
    INT 7UInt16
    INT 7UInt32
    INT 7UInt64
    INT 7USize
    SEMI
    EOF
    |}]

let%expect_test "lexer: every float suffix" =
  dump_tokens
    "1.5Float32 1.5Float64 1Float32 1Float64 1e3Float32 1.5 1_0.5Float64\n";
  [%expect
    {|
    FLOAT 1.5Float32
    FLOAT 1.5Float64
    FLOAT 1.Float32
    FLOAT 1.Float64
    FLOAT 1000.Float32
    FLOAT 1.5
    FLOAT 10.5Float64
    SEMI
    EOF
    |}]

let%expect_test "lexer: every suffix in hex form" =
  dump_tokens
    "0x7Int8 0x7Int16 0x7Int32 0x7Int64 0x7ISize 0x7UInt8 0x7UInt16 0x7UInt32 \
     0x7UInt64 0x7USize\n";
  [%expect
    {|
    INT 7Int8
    INT 7Int16
    INT 7Int32
    INT 7Int64
    INT 7ISize
    INT 7UInt8
    INT 7UInt16
    INT 7UInt32
    INT 7UInt64
    INT 7USize
    SEMI
    EOF
    |}]

let%expect_test "lexer: every suffix in binary form" =
  dump_tokens
    "0b1Int8 0b1Int16 0b1Int32 0b1Int64 0b1ISize 0b1UInt8 0b1UInt16 0b1UInt32 \
     0b1UInt64 0b1USize\n";
  [%expect
    {|
    INT 1Int8
    INT 1Int16
    INT 1Int32
    INT 1Int64
    INT 1ISize
    INT 1UInt8
    INT 1UInt16
    INT 1UInt32
    INT 1UInt64
    INT 1USize
    SEMI
    EOF
    |}]

let%expect_test "lexer: every suffix in octal form" =
  dump_tokens
    "0o7Int8 0o7Int16 0o7Int32 0o7Int64 0o7ISize 0o7UInt8 0o7UInt16 0o7UInt32 \
     0o7UInt64 0o7USize\n";
  [%expect
    {|
    INT 7Int8
    INT 7Int16
    INT 7Int32
    INT 7Int64
    INT 7ISize
    INT 7UInt8
    INT 7UInt16
    INT 7UInt32
    INT 7UInt64
    INT 7USize
    SEMI
    EOF
    |}]

let%expect_test "lexer: the match keyword and the arrow" =
  dump_tokens "match => _\n";
  [%expect {|
    KW match
    =>
    _
    SEMI
    EOF
    |}]

let%expect_test "lexer: an identifier may start with an underscore" =
  dump_tokens "_ _x x_ _1\n";
  [%expect
    {|
    _
    IDENT _x
    IDENT x_
    IDENT _1
    SEMI
    EOF
    |}]

let%expect_test "lexer: logical compound assignment" =
  dump_tokens "&&= ||= && = || =";
  [%expect {|
    &&=
    ||=
    &&
    =
    ||
    =
    EOF
    |}]

let%expect_test "lexer: a byte order mark only counts at the start" =
  dump_tokens "\xEF\xBB\xBFx \xEF\xBB\xBF";
  [%expect
    {|
    IDENT x
    ERROR
    EOF
    error unexpected character
    |}]

let%expect_test "lexer: a char literal that isn't utf 8 is an error" =
  dump_tokens "'\xff'";
  [%expect {|
    ERROR
    EOF
    error invalid char literal
    |}]
