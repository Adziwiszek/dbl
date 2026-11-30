(* This file is part of DBL, released under MIT license.
 * See LICENSE for details.
 *)

open Common

type info =
  | FunInfo of 
    { args : CPS.var list
    ; body : CPS.cexp option ref
    }

type env_t = { info: info; used: int ref; called: int ref }
type t = env_t Var.Map.t 

let find = Var.Map.find

let use env = function
  | CPS.Var v | CPS.Label v -> (find v env).used |> incr
  | _ -> ()
let useLess env = function
  | CPS.Var v | CPS.Label v -> (find v env).used |> decr
  | _ -> ()
let usedOnce env v = !((find v env).used) = 1
let used env v = !((find v env).used) > 0

let rec count_data p env =
  match p with
  | CPS.Ctor(_, vs, v, e) -> 
    List.iter (use env) vs;
    count_data e env
	| CPS.App(v, vs) -> 
    List.iter (use env) vs; env
	| CPS.Fix(funs, e) -> 
    let env'  = List.fold_left (Fun.flip Env.add_fun) env funs in 
    List.fold_left (fun env (_, _, e) -> count_statistics e env) env' funs
    |> count_statistics e
	| CPS.Switch(v, clauses) -> 
    List.fold_left (fun env (_, body) -> count_statistics body env) env clauses
    |> incr_var_usage v
  | CPS.Halt v -> use env v; env

let contract p = p
