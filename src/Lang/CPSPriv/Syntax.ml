
type var = Var.t

type value =
	| Var of var
	| Int of int
  | Int64 of int64
	| String of string
  | Extern of string

type cexp =
  | Ctor of int * value list * var * cexp
	| App of value * value list
	| Fix of (var * var list * cexp) list * cexp
	| Match of value * clause list
  | Label of var * cexp
  | Shift0 of value * var list * var * cexp
  | Reset0 of value * value list * cexp * return_clause * cexp
  | Halt of value

and clause = var list * cexp

and return_clause = var * cexp

type cont = value -> cexp 

type program = cexp
