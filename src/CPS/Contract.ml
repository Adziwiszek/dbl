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
let enter = Var.Map.add

let use env = function
  | CPS.Var v | CPS.Label v -> (find v env).used |> incr
  | _ -> ()
let useLess env = function
  | CPS.Var v | CPS.Label v -> (find v env).used |> decr
  | _ -> ()
let usedOnce env v = !((find v env).used) = 1
let used env v = !((find v env).used) > 0

let call env = function
  | CPS.Var v ->
    let { used; called; _ } = find v env in
    incr used; incr called
  | _ -> ()

let enterFN env (f, vs, e) =
  let info =
    { used = ref 0
    ; called = ref 0
    ; info = FunInfo
      { args = vs
      ; body = ref (Some e)
      }
    }
  in enter f info env

let rec count_data p env =
  match p with
  | CPS.Ctor(_, vs, v, e) ->
    List.iter (use env) vs;
    count_data e env
	| CPS.App(v, vs) ->
    List.iter (use env) vs; env
	| CPS.Fix(funs, e) ->
    List.fold_left enterFN env funs
    |> count_data e
    (* TODO: check if function is escaping (used <> called)
       if so then don't drop args *)
  | CPS.Switch(v, cls) ->
    use env v;
    List.fold_left (fun env (_, e) -> count_data e env) env cls
  | CPS.Halt v ->
    use env v; env


let contract p = p
