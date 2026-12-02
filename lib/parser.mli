(* SPDX-License-Identifier: Apache-2.0 *)

exception Failed

val parse : ('a -> Tokens.token * Ast.span) -> 'a -> Ast.decl list
