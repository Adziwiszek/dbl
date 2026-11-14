(* This file is part of DBL, released under MIT license.
 * See LICENSE for details.
 *)

open Common

type finfo = CPS.var * CPS.var list * CPS.cexp

module Env : sig
  type t

  val initial : t

  val add_fun        : finfo -> t -> t
  val incr_fun_usage : CPS.var -> t -> t
  val get_fun_usage  : CPS.var -> t -> int

  val print_all_funs : t -> unit

  val subst : CPS.value -> CPS.value list -> t -> CPS.cexp

  val available_beta_contr : t -> int
end = struct
  type fun_info = 
    { usages : int 
    ; args : CPS.var list
    ; body : CPS.cexp
    }

  type t = 
    { funs : fun_info Var.Map.t
    }

  let initial = { funs = Var.Map.empty }

  let add_fun (f, vs, body) env = { env with 
      funs = Var.Map.add f 
      { usages = 0
      ; args = vs
      ; body = body
      } 
      env.funs 
    } 

  let incr_fun_usage f env = 
    let funs' = 
      match Var.Map.find_opt f env.funs with
      | None -> env.funs
      | Some i -> Var.Map.add f { i with usages = i.usages + 1 } env.funs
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

  let get_var_from_val v =
    match v with
    | CPS.Var f -> f
    | _ -> failwith "Impossible! Applying non-variable to arguments"

  let subst_var v env =
    match v with
    | CPS.Var v' ->
      begin match Var.Map.find_opt v' env with
      | None -> v
      | Some value -> value
      end
    | _ -> v

  let rec aux_subst e env =
    match e with
    | CPS.Ctor(n, vs, v, e) -> 
      CPS.Ctor(n, vs, v, aux_subst e env)
    | CPS.App(v, vs) ->
      CPS.App(
        subst_var v env,
        List.map (fun v -> subst_var v env) vs
      )
    | CPS.Fix(funs, e) -> 
      CPS.Fix(
        List.map (fun (f, vs, body) -> (f, vs, aux_subst body env)) funs,
        aux_subst e env
      )
    | CPS.Switch(v, clauses) ->
      CPS.Switch(
        subst_var v env, 
        List.map (fun (vars, body) -> (vars, aux_subst body env)) clauses
      )
    | CPS.Halt _ -> e

  let subst v vs env = 
    let f = get_var_from_val v in
    let f_info = Var.Map.find f env.funs in
    let mapping = List.combine f_info.args vs |> Var.Map.of_list in
    aux_subst f_info.body mapping

  let available_beta_contr env =
    Var.Map.fold (fun _ finfo acc -> acc + (if finfo.usages = 1 then 1 else 0))
    env.funs 0
end

let val_incr_usage env v = 
  match v with
  | CPS.Var f -> Env.incr_fun_usage f env
  | _ -> env

let rec count_fun_apps p env =
  match p with
  | CPS.Ctor(_, _, _, e) -> count_fun_apps e env

	| CPS.App(v, vs) -> 
    let env' = val_incr_usage env v in
    (*List.fold_left val_incr_usage env' vs*)
    env'

	| CPS.Fix(funs, e) -> 
    let env' = List.fold_left (Fun.flip Env.add_fun) env funs in 
    List.fold_left (fun env (_, _, e) -> count_fun_apps e env) env' funs
    |> count_fun_apps e

	| CPS.Switch(_, clauses) -> 
    List.fold_left (fun env (_, body) -> count_fun_apps body env) env clauses

  | CPS.Halt _ -> env

let can_beta_contract v env =
  match v with
  | CPS.Var f -> 
    print_endline ("checking betacont for = " ^ f.name ^ (UID.to_string f.uid));
    Env.get_fun_usage f env = 1
  | _ -> false

let rec beta_contraction env p =
  match p with
  | CPS.Ctor(n, vs, v, e) -> 
    CPS.Ctor(n, vs, v, beta_contraction env e)

	| CPS.App(v, vs) ->
    begin match v with
    | CPS.Var f ->
      if Env.get_fun_usage f env  = 1 
      then let p' = Env.subst v vs env in
        print_endline ("substituted " ^ (Var.unique_name f));
        SExpr.pretty_stdout (Lang.CPS.to_sexpr p');
        p'
      else p
    | _ -> p
    end

	| CPS.Fix(funs, e) -> 
    let funs' = 
      funs
      (*|> List.map (fun (f, vars, body) -> (f, vars, beta_contraction env body))*)
      (*|> List.filter (fun (f, _, _) -> Env.get_fun_usage f env <> 1)*)
    in
    let rest = beta_contraction env e in
    if List.length funs' > 0 then CPS.Fix(funs', rest) else rest

	| CPS.Switch(v, clauses) ->
    CPS.Switch(
      v,
      List.map (fun (vs, e) -> (vs, beta_contraction env e)) clauses
    )

  | CPS.Halt _ -> p

let rec constant_folding limit p =
  let env = count_fun_apps p Env.initial in
  Env.print_all_funs env;
  if Env.available_beta_contr env = 0 || limit = 0 then p
  else p
    |> beta_contraction env
    |> constant_folding (limit - 1)

let opt_program p = 
  constant_folding 1 p
  (*
  let env = count_fun_apps p Env.initial in
  Env.print_all_funs env;
  beta_contraction env p
  *)
