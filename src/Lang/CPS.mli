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

  | Mcont of value * delim
  (** Runtime construct that is responsible for running the meta-continuation.
    The value is the result of translating resets body and delim remembers
    information stored at the delimeter. *)

  | Shift of value * value * var
  (** Runtime shift operator.
    This is how its behavior at runtime can be described:
    shift l acc k ((l', d, k') :: m) s =
      if l = l' then
        s (reify ((l', d, k) :: acc)) k' m
      else
        shift l ((l', d, k) :: acc)) k' m s

    First value is the label, second the continuation and the third is a
    variable that holds shifts body in a form of a function.

    m is the meta-continuation stack.
    s is the expression that appeard under Shift0. It captures the current
    continuation, up to the nearest matching label.

    Shift accumulates in acc delimiters and continuations up to the nearest
    delimeter with matching label and then uses reify (also a runtime function)
    to transform the meta-continuation stack into a callable continuation.
   *)

  | Halt of value

and clause = var list * cexp
(** List of variables that will be bound to values of a constructor
  and claues body. *)

and delim = value * value list * value
(** Delimeter. Holds label, values stored at the delimeter and a variable
 that stores function for the return clause *)

type cont = value -> cexp 

(** Program *)
type program = cexp

(** Produce S-expression that represents given program *)
val to_sexpr : program -> SExpr.t
