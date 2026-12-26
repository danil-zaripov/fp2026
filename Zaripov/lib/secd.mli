[@@@ocaml.text "/*"]

(** Copyright 2021-2024, Kakadu and contributors *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

type instr =
  | Access of int
  | Closure of instr list
  | Let
  | Endlet
  | Apply
  | Return
  | Mem of instr list * instr list (** closure code and environment *)
  | Const of int
  | Add
  | Sub
  | Mul
  | Div
  | Eq
  | Ge
  | Le
  | Geq
  | Leq
  | Ineq
  | Or
  | And
  | Constr of int * int (** id, arguments count *)
  | Adt of int * instr list
  | CheckConstrId of int
  | GetConstrField of int
  | If of instr list * instr list
  | Err
[@@deriving show]

type data =
  | DClosure of instr list * data list (** closure code and environment *)
  | DConstr of int * data list
  | DConst of int
[@@deriving show]

val compile : Debruijn.de_bruijn -> instr list

type error = string

val eval : instr list -> (data, error) result
