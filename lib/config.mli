(* SPDX-License-Identifier: Apache-2.0 *)

type toolchain = { assembler : string list; linker : string list }

val assembler : unit -> string
val linker : unit -> string
val toolchain : unit -> toolchain
