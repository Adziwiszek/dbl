(* This file is part of DBL, released under MIT license.
 * See LICENSE for details.
 *)

(** CPS Language. It is the result of translation from Untyped language. *)

type var = Var.t

type value =
	| Var of var
	| Int of int
  | Int64 of int64
	| String of string
  | Extern of string

type cexp =
  | Ctor of int * value list * var * cexp
  (** Fully applied constructor of ADT.
      `int`, identifier
      `value list`, converted values that this ctor was applied to
      `var`, a variable this constructor will be bound to
      `cexp`, continuation
   *)

	| App of value * value list
  (** Application of a function to its arguments. *)

	| Fix of (var * var list * cexp) list * cexp
  (** List of mutually recursive functions.
      Tuple `var * var list * cexp` represents a function:
      - `var`, a variable this function is bound to
      - `var list`, function arguments
      - `cexp`, function body
   *)

	| Match of value * clause list
  (** 
      `value`, thing being matched
      `clause list`, list of clauses
  *)

  (** Algebraic effect operators that will be translated to runtime function
    calls during translation from CPS to CFG. *)
  | Label of var * cexp
  (** Generating fresh runtime label *)

  | Shift0 of value * var list * var * cexp
  (** Shift0 operator.
    1) runtime label
    2) list of variables that represent values stored at
      the delimiter
    3) continuation variable
    4) body 
  *)

  | Reset0 of value * value list * cexp * return_clause * cexp
  (** Reset-0 operator. Parameters in order of appearance:
    1) runtime label
    2) stored values
    3) Reset-0 body
    4) return clause
    5) a continuation that will be pushed to the frame stack
       during runtime
  *)

  | Halt of value

and clause = var list * cexp
(** List of variables that will be bound to values of a constructor
  and claues body. *)

and return_clause = var * cexp
(** Return clause of the Reset0 operator. *)

type cont = value -> cexp 

(** Program *)
type program = cexp

(** Produce S-expression that represents given program *)
val to_sexpr : program -> SExpr.t
