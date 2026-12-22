(* This file is part of DBL, released under MIT license.
 * See LICENSE for details.
 *)

open Common

let rec cc p =
  match p with
  (* TODO: use closures *)
	| CPS.Fix(funs, e) -> p

  (* TODO: when calling v create a closure for it *)
	| CPS.App(v, vs) -> p

  (* In other cases we just call cc *)
  | CPS.Ctor(n, vs, v, e) -> CPS.Ctor(n, vs, v, cc e)
	| CPS.Match(v, clauses) ->
    CPS.Match(v, List.map (fun (vs, e) -> (vs, cc e)) clauses)
  | CPS.Label(v, e) -> CPS.Label(v, cc e)
  | CPS.Mcont(b, (l, vs, ret)) -> p
  | CPS.Shift(l, k, b) -> p
  | CPS.Halt v -> p

let convert p = p

