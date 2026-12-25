(* This file is part of DBL, released under MIT license.
 * See LICENSE for details.
 *)

module C = ClosureLang
module CPS = Lang.CPS
module S = Lang.Untyped
module T = Lang.CPS

let rec fv (cexp : CPS.cexp) : Var.Set.t =
  let of_val = function CPS.Var x -> Var.Set.singleton x | _ -> Var.Set.empty in
  let of_vals vs =
    List.fold_left (fun s v -> Var.Set.union s (of_val v)) Var.Set.empty vs in
  match cexp with
  | CPS.Ctor(_, vs, v, k) -> Var.Set.union (of_vals vs) (Var.Set.remove v (fv k))
  | CPS.App(v, vs) -> of_vals (v :: vs)
  | CPS.Halt v -> of_val v
  | CPS.Fix(funs, k) ->
    let bound = Var.Set.of_list (List.map (fun (f, _, _) -> f) funs) in
    let in_funs =
      List.fold_left (fun acc (_, args, body) ->
        Var.Set.union acc (Var.Set.diff (fv body) (Var.Set.of_list args)))
        Var.Set.empty funs in
    Var.Set.diff (Var.Set.union in_funs (fv k)) bound
  | CPS.Match(v, cls) ->
    List.fold_left (fun acc (xs, b) ->
      Var.Set.union acc (Var.Set.diff (fv b) (Var.Set.of_list xs)))
      (of_val v) cls
  | CPS.Label(l, e) -> Var.Set.(diff (fv e) (singleton l))
  | CPS.Mcont(v, (l, vs, ret)) ->
    Var.Set.(of_vals (v :: l :: vs) |> union (of_val ret))
  | CPS.Shift(l, k, b) -> Var.Set.union (of_vals [l; k]) (Var.Set.singleton b)

and group_fv (defs : (CPS.var * CPS.var list * CPS.cexp) list) =
  let names = Var.Set.of_list (List.map (fun (f, _, _) -> f) defs) in
  List.fold_left
    (fun s (_, args, b) ->
      Var.Set.union s (Var.Set.diff (fv b) (Var.Set.of_list args)))
    Var.Set.empty defs
  |> fun s -> Var.Set.diff s names
