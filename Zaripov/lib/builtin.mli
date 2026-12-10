[@@@ocaml.text "/*"]

(** Copyright 2021-2024, Kakadu and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

(** debruijn indices for builtin functions *)

val bIf : int
val bEq : int
val bAdd : int
val bSub : int
val bMul : int
val bDiv : int
val bLe : int
val bGe : int
val bLeq : int
val bGeq : int
val bIneq : int
val bOr : int
val bAnd : int
val bConstr : int
val bCheckConstrId : int
val bGetField : int

(** Errors. E.g. an unhandled case in match expression *)
val bErr : int
