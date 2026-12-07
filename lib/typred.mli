(* SPDX-License-Identifier: Apache-2.0 *)

open Types

val compatible : want:ty -> got:ty -> bool
val is_lvalue : Tast.texpr -> bool
val is_integer : ty -> bool
val is_num_lit : Ast.expr -> bool
val is_plain : Ast.binding -> bool
val cast_ok : src:ty -> tgt:ty -> bool
val binop_accepts : Ast.binop -> ty -> bool
val unop_accepts : Ast.unop -> ty -> bool
