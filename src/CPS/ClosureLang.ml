(* This file is part of DBL, released under MIT license.
 * See LICENSE for details.
 *)

(** CPS Language with instructions for handling closures. It behaves mostly
 like the normal CPS language, for detailed description go to src/Lang/CPS.mli.
 *)

type var = Var.t

type value =
	| Var of var
	| Int of int
  | Int64 of int64
	| String of string
  | Extern of string

type cexp =
  | Let of var * simp_exp * cexp
	| App of value * value list
	| Switch of value * cexp list
  | Label of var * cexp
  | Mcont of value * delim
  | Shift of value * value * var
  | Halt of value

and simp_exp =
  | Tuple of value list
  | Proj of int * value
  | Value of value

and delim = value * value list * value

type func =
  { name : var
  ; args : var list
  ; body : cexp
  ; env : var
  }

type cont = value -> cexp

type program = cexp
