(* This file is part of DBL, released under MIT license.
 * See LICENSE for details.
 *)

open Common

module Env : sig
  type t

  val initial : t

  val add_fun        : CPS.var -> t -> t
  val incr_fun_usage : CPS.var -> t -> t
  val get_fun_usage  : CPS.var -> t -> int

  val print_all_funs : t -> unit
end = struct
  type fun_info = 
    { usages : int }

  type t = 
    { funs : fun_info Var.Map.t
    }

  let initial = { funs = Var.Map.empty }

  let add_fun f env = { env with funs = Var.Map.add f { usages = 0 } env.funs } 

  let incr_fun_usage f env = 
    let funs' = 
      match Var.Map.find_opt f env.funs with
      | None -> env.funs
      | Some i -> Var.Map.add f { usages = i.usages + 1 } env.funs
    in 
    { env with funs = funs' }

  let get_fun_usage f env =
    match Var.Map.find_opt f env.funs with
    | None -> 0
    | Some i -> i.usages

  let print_all_funs env =
    Var.Map.iter (fun f info -> 
      print_endline 
        ("Function " ^ f.name ^ (UID.to_string f.uid) ^ " used " 
        ^ (string_of_int info.usages) ^ " times.")
    ) env.funs
end

let val_incr_usage env v = 
  match v with
  | CPS.Var f -> Env.incr_fun_usage f env
  | _ -> env

let rec count_stats p env =
  match p with
  | CPS.Ctor(_, _, _, e) -> count_stats e env
	| CPS.App(v, vs) -> 
    let env' = val_incr_usage env v in
    List.fold_left val_incr_usage env' vs
	| CPS.Fix(funs, e) -> 
    let env' = List.fold_left (fun env (f, _, _) -> Env.add_fun f env) env funs in 
    List.fold_left (fun env (_, _, e) -> count_stats e env) env' funs
    |> count_stats e
	| CPS.Switch(_, clauses) -> 
    List.fold_left (fun env (_, body) -> count_stats body env) env clauses
  | CPS.Halt _ -> env

let opt_program p = 
  let env = count_stats p Env.initial in
  Env.print_all_funs env;
  p
