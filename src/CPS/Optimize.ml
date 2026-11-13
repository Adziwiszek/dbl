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

  let print_all_funs =
    Var.Map.iter (fun f info -> 
      print_endline ("Function " ^ f.name ^ " used " ^ (string_of_int info.usages) ^ " times.")
    )
end


let opt_program p = p
