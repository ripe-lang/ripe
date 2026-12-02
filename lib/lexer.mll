(* SPDX-License-Identifier: Apache-2.0 *)

{
open Tokens

let max_intsuf_len = String.length "UInt64"
let max_floatsuf_len = String.length "Float32"

(* A span is a plain offset so the lexbuf needs no positions *)
let lexbuf_of_string src =
  Lexing.from_string ~with_positions:false src

let lexbuf_span lexbuf =
  Span.make ~lo:lexbuf.Lexing.lex_start_pos ~hi:lexbuf.Lexing.lex_curr_pos

let int_token suf text =
  match Int64.of_string_opt text with
  | Some v -> INT (v, suf)
  | None -> ERROR "literal out of range"

(* The suffix parser stays OUT of the lexer rule *)
let split_int_suffix text =
  let start = max 0 (String.length text - max_intsuf_len) in
  let is_suffix_start = function 'I' | 'U' -> true | _ -> false in
  match String.find_first_index is_suffix_start ~start text with
  | None -> (text, None)
  | Some i ->
      let body, suffix = String.cut_first i text in
      (body, Some suffix)

let radix_int_token text =
  let body, suf = split_int_suffix text in
  int_token suf body

(* The unsigned prefix lets literals past the signed max still parse *)
let decimal_int_token text =
  let body, suf = split_int_suffix text in
  int_token suf ("0u" ^ body)

let float_token text =
  let len = String.length text in
  let start = len - max_floatsuf_len in
  if start > 0 && text.[start] = 'F' then
    let body, suffix = String.cut_first start text in
    FLOAT (float_of_string body, Some suffix)
  else FLOAT (float_of_string text, None)

let char_token inner =
  let d = String.get_utf_8_uchar inner 0 in
  if not (Uchar.utf_decode_is_valid d) then
    ERROR "invalid char literal"
  else if Uchar.utf_decode_length d <> String.length inner then
    ERROR "more than one char"
  else CHAR (Uchar.to_int (Uchar.utf_decode_uchar d))
}

let decdig  = ['0'-'9']
let hexdig  = ['0'-'9' 'a'-'f' 'A'-'F']
let bindig  = ['0'-'1']
let octdig  = ['0'-'7']
let decdigs = decdig (decdig | '_')*
let hexdigs = hexdig (hexdig | '_')*
let bindigs = bindig (bindig | '_')*
let octdigs = octdig (octdig | '_')*
let exp     = ['e' 'E'] ['+' '-']? decdigs
let alpha   = ['a'-'z' 'A'-'Z' '_']
let alnum   = alpha | decdig
let intsuf  = "Int" | ("Int" | "UInt") ("8" | "16" | "32" | "64") | "ISize" | "USize"
let floatsuf = "Float" ("32" | "64")
let white   = [' ' '\t']+
let newline = '\r' | '\n' | "\r\n"

rule read_token = parse
  | "\xEF\xBB\xBF" {
      if lexbuf.Lexing.lex_start_pos = 0 then read_token lexbuf
      else ERROR "unexpected character"
    }
  | white { read_token lexbuf }
  | "//" [^ '\n' '\r']* { read_token lexbuf }
  | "/*" { read_block_comment 0 lexbuf }
  | newline { read_token lexbuf }
  | ('0' ['x' 'X'] hexdigs intsuf?) as n { radix_int_token n }
  | ('0' ['b' 'B'] bindigs intsuf?) as n { radix_int_token n }
  | ('0' ['o' 'O'] octdigs intsuf?) as n { radix_int_token n }
  | '0' ['x' 'X' 'b' 'B' 'o' 'O'] alnum*
      { ERROR "invalid number literal" }
  | decdigs '.' decdigs exp? floatsuf? as n { float_token n }
  | decdigs exp floatsuf? as n { float_token n }
  | decdigs floatsuf as n { float_token n }
  | (decdigs intsuf?) as n { decimal_int_token n }
  | '_' { UNDERSCORE }
  | alpha alnum* as n {
      match find_keyword n with
      | Some t -> t
      | None -> IDENT n
    }
  | "==" { EQ }
  | "=>" { FATARROW }
  | "->" { ARROW }
  | "!=" { NEQ }
  | "<=" { LTE }
  | ">=" { GTE }
  | "<<=" { LSHIFT_ASSIGN }
  | ">>=" { RSHIFT_ASSIGN }
  | "<<" { LSHIFT }
  | ">>" { RSHIFT }
  | '<' { LT }
  | '>' { GT }
  | "&&" { AND }
  | "||" { OR }
  | "+=" { PLUS_ASSIGN }
  | "-=" { MINUS_ASSIGN }
  | "*=" { STAR_ASSIGN }
  | "/=" { SLASH_ASSIGN }
  | "%=" { PERCENT_ASSIGN }
  | "&=" { AMP_ASSIGN }
  | "|=" { PIPE_ASSIGN }
  | "^=" { CARET_ASSIGN }
  | "&&=" { AND_ASSIGN }
  | "||=" { OR_ASSIGN }
  | '!' { BANG }
  | '+' { PLUS }
  | '-' { MINUS }
  | '*' { STAR }
  | '/' { SLASH }
  | '%' { PERCENT }
  | '&' { AMP }
  | '|' { PIPE }
  | '~' { TILDE }
  | "..=" { DOTDOTEQ }
  | ".." { DOTDOT }
  | '.' { DOT }
  | ';' { SEMI }
  | '=' { ASSIGN }
  | '(' { LPAREN }
  | ')' { RPAREN }
  | '[' { LBRACKET }
  | ']' { RBRACKET }
  | '{' { LBRACE }
  | '}' { RBRACE }
  | ':' { COLON }
  | ',' { COMMA }
  | '^' { CARET }
  | '@' { AT }
  | '$' { DOLLAR }
  (* TODO(ede5): The lexer should take \u{...} escapes in chars and strings *)
  | "'\\0'" { CHAR 0 }
  | "'\\n'" { CHAR (Char.code '\n') }
  | "'\\r'" { CHAR (Char.code '\r') }
  | "'\\t'" { CHAR (Char.code '\t') }
  | "'\\\\'" { CHAR (Char.code '\\') }
  | "'\\''" { CHAR (Char.code '\'') }
  | '\'' '\\' (newline | [^ '\r' '\n']) '\''  {
      ERROR ("unknown escape: " ^ Lexing.lexeme lexbuf)
    }
  | '\'' [^ '\'' '\\' '\r' '\n']+ '\''  {
      let inner =
        Lexing.sub_lexeme lexbuf
          (lexbuf.Lexing.lex_start_pos + 1)
          (lexbuf.Lexing.lex_curr_pos - 1)
      in
      char_token inner
    }
  | "''" { ERROR "empty char literal" }
  | '\'' ('\\' [^ '\r' '\n']?)? [^ '\'' '\\' '\r' '\n' ' ' '\t' '(' ')' '[' ']' '{' '}' ',' ';']* {
      ERROR "unterminated char literal"
    }
  | '"' {
      let start = lexbuf.Lexing.lex_start_pos in
      let t = read_string (Buffer.create 16) lexbuf in
      (* The span includes quotes *)
      lexbuf.Lexing.lex_start_pos <- start;
      t
    }
  | eof { EOF }
  | _ { ERROR "unexpected character" }


and read_string strbuf = parse
  | '"' { STRING (Buffer.contents strbuf) }
  | '\\' 'n' { Buffer.add_char strbuf '\n'; read_string strbuf lexbuf }
  | '\\' 'r' { Buffer.add_char strbuf '\r'; read_string strbuf lexbuf }
  | '\\' 't' { Buffer.add_char strbuf '\t'; read_string strbuf lexbuf }
  | '\\' '\\' { Buffer.add_char strbuf '\\'; read_string strbuf lexbuf }
  | '\\' '"' { Buffer.add_char strbuf '"'; read_string strbuf lexbuf }
  | '\\' '0' { Buffer.add_char strbuf '\000'; read_string strbuf lexbuf }
  (* The lexer continues until the string closes *)
  | '\\' [^ '\r' '\n'] {
      let span =
        Span.make ~lo:(lexbuf.Lexing.lex_start_pos + 1)
          ~hi:lexbuf.Lexing.lex_curr_pos
      in
      Diagnostic.emit (Diagnostic.error span "unknown escape");
      read_string strbuf lexbuf
    }
  | '\\' { read_string strbuf lexbuf }
  (* The newline goes back so the next line lexes as code *)
  | newline {
      lexbuf.Lexing.lex_curr_pos <- lexbuf.Lexing.lex_start_pos;
      ERROR "unterminated string"
    }
  | [^ '"' '\\' '\r' '\n']+  {
      Buffer.add_string strbuf (Lexing.lexeme lexbuf);
      read_string strbuf lexbuf
    }
  | eof { ERROR "unterminated string" }

and read_block_comment depth = parse
  | "/*" { read_block_comment (depth + 1) lexbuf }
  | "*/"    {
      if depth = 0 then read_token lexbuf
      else read_block_comment (depth - 1) lexbuf
    }
  | eof { ERROR "unterminated block comment" }
  | _ { read_block_comment depth lexbuf }

{
let lex lexbuf =
  let t = read_token lexbuf in
  let span = lexbuf_span lexbuf in
  begin match t with
  | ERROR msg -> Diagnostic.emit (Diagnostic.error span "%s" msg)
  | _ -> ()
  end;
  (t, span)

type t = {
  lexbuf : Lexing.lexbuf;
  mutable last : token;
  mutable last_hi : int;
  mutable pending : (token * Span.t) option;
  mutable depth : int;
}

let of_string src =
  {
    lexbuf = lexbuf_of_string src;
    last = SEMI;
    last_hi = 0;
    pending = None;
    depth = 0;
  }

let ends_step = function
  | IDENT _ | INT _ | FLOAT _ | STRING _ | CHAR _ | TRUE | FALSE | BREAK
  | CONTINUE | RETURN | RPAREN | RBRACKET | RBRACE | UNDERSCORE ->
      true
  | _ -> false

let is_infix = function
  | PLUS | MINUS | STAR | SLASH | PERCENT | EQ | NEQ | LT | GT | LTE | GTE
  | AND | OR | AMP | PIPE | CARET | LSHIFT | RSHIFT ->
      true
  | _ -> false

let has_line_break lexbuf lo hi =
  let rec go i =
    i < hi
    && (match Bytes.get lexbuf.Lexing.lex_buffer i with
       | '\n' | '\r' -> true
       | _ -> go (i + 1))
  in
  go lo

let space_at lexbuf i =
  i < lexbuf.Lexing.lex_buffer_len
  && match Bytes.get lexbuf.Lexing.lex_buffer i with
     | ' ' | '\t' -> true
     | _ -> false

(* The space keeps -1 on its own line a value of its own *)
let goes_on lexbuf (t, span) =
  match t with
  | RPAREN | RBRACKET | RBRACE -> true
  | t -> is_infix t && space_at lexbuf (Span.hi span)

let emit st ((t, span) as tok) =
  begin match t with
  | LPAREN | LBRACKET | LBRACE -> st.depth <- st.depth + 1
  | RPAREN | RBRACKET | RBRACE -> st.depth <- st.depth - 1
  | _ -> ()
  end;
  st.last <- t;
  st.last_hi <- Span.hi span;
  tok

let read st =
  match st.pending with
  | Some tok ->
      st.pending <- None;
      emit st tok
  | None ->
      let tok = lex st.lexbuf in
      if
        ends_step st.last
        && (if fst tok = EOF then st.depth <= 0
            else has_line_break st.lexbuf st.last_hi (Span.lo (snd tok)))
        && not (goes_on st.lexbuf tok)
      then begin
        st.pending <- Some tok;
        emit st (SEMI, Span.make ~lo:st.last_hi ~hi:st.last_hi)
      end
      else emit st tok
}
