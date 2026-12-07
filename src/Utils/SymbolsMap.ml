(* This file is part of DBL, released under MIT license.
 * See LICENSE for details.
 *)

(** Symbols Map that collects information about variables
  *) 

type symbol_kind = Value | Function | Parameter | Constructor | Label

type symbol = {
  name : Var.t;
  kind : symbol_kind;
  pos : Position.t option;
  type_text : string option;
}

type symbols = symbol Var.Map.t

let empty = Var.Map.empty
