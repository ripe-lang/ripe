(* SPDX-License-Identifier: Apache-2.0 *)

type stage = Tokens | Ast | Resolve | Tast | Check | Asm | Obj | Bin

val stage_name : stage -> string
val compile : stage -> out:string -> string list -> string -> unit
val ice : string -> 'a
