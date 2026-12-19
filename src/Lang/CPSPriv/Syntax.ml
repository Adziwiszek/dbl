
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
  | Mcont of value * delim
  | Shift of value * value * var
  | Halt of value

and clause = var list * cexp

and delim = value * value list * value

type cont = value -> cexp 

type program = cexp
