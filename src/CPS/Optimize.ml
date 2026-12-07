(* This file is part of DBL, released under MIT license.
 * See LICENSE for details.
 *)

open Common

type finfo = CPS.var * CPS.var list * CPS.cexp

let set_sub set1 set2 =
  Var.Set.filter (fun v -> Var.Set.find_opt v set2 |> Option.is_none) set1

let fv (cexp : CPS.cexp) : Var.Set.t =
  let val_to_var_set vs =
    List.filter_map (fun v -> match v with | CPS.Var f -> Some f | _ -> None) vs
    |> Var.Set.of_list
  in
  let rec aux cexp fv =
    match cexp with
    | CPS.Fix(funs, e) ->
      let f_vars = List.fold_left (fun acc (f, _, _) -> Var.Set.add f acc) Var.Set.empty funs in
      let fv_e = aux e fv in
      set_sub fv_e f_vars
    | CPS.App(v, vs) ->
      let vars = val_to_var_set (v :: vs) in
      Var.Set.union fv vars
    | CPS.Ctor(_, vs, v, e) ->
      let e_fv = aux e fv in
      let vars = val_to_var_set (CPS.Var v :: vs) in
      Var.Set.union e_fv vars
    | CPS.Switch(v, cls) ->
      let cls_fv = List.map (fun (vs, b) -> 
        let vs_set = Var.Set.of_list vs in
        let b_fv = aux b Var.15:45:03
    | CPS.Halt (CPS.Var f) -> Var.Set.add f fv
    | CPS.Halt _ -> fv
  in aux cexp Var.Set.empty

module Env : sig
  type t

  val initial : t

  val add_fun        : finfo -> t -> t
  val incr_fun_usage : CPS.var -> t -> t
  val incr_fun_apps : CPS.var -> t -> t
  val get_fun_usage  : CPS.var -> t -> int
  val get_fun_apps  : CPS.var -> t -> int

  val update_fun_body : CPS.var -> CPS.cexp -> t -> t

  val print_all_funs : t -> unit

  val subst : CPS.value -> CPS.value list -> t -> CPS.cexp

  val available_beta_contr : t -> int

  val can_contract : CPS.var -> t -> bool
end = struct
  type fun_info = 
    { usages : int 
    ; apps : int
    ; args : CPS.var list
    ; body : CPS.cexp
    ; selfRec : bool
    }

  type t = 
    { funs : fun_info Var.Map.t
    }

  let initial = { funs = Var.Map.empty }

  let add_fun (f, vs, body) env = 
    match Var.Map.find_opt f env.funs with
    | Some _ -> env
    | None ->
      { funs = Var.Map.add f 
        { usages = 0
        ; apps = 0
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
    { funs = funs' }

  let incr_fun_apps f env = 
    let funs' = 
      match Var.Map.find_opt f env.funs with
      | None -> env.funs
      | Some i -> Var.Map.add f { i with apps = i.apps + 1 } env.funs
    in 
    { funs = funs' }

  let get_fun_usage f env =
    match Var.Map.find_opt f env.funs with
    | None -> 0
    | Some i -> i.usages

  let get_fun_apps f env =
    match Var.Map.find_opt f env.funs with
    | None -> 0
    | Some i -> i.apps

  let update_fun_body f body env =
    let funs' =
      match Var.Map.find_opt f env.funs with
      | None -> env.funs
      | Some i -> Var.Map.add f { i with body = body } env.funs
    in
    { funs = funs' }

  let print_all_funs env =
    Var.Map.iter (fun f info -> 
      print_endline 
        ("Function " ^ (Var.unique_name f) ^ " used " 
        ^ (string_of_int info.usages) ^ " times | Applied "
        ^ (string_of_int info.apps) ^ " times.")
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
      CPS.Ctor(
        n, 
        List.map (fun v -> subst_var v env) vs, 
        v, 
        aux_subst e env
      )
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
    | CPS.Halt v -> CPS.Halt (subst_var v env)

  let subst v vs env = 
    let f = get_var_from_val v in
    let f_info = Var.Map.find f env.funs in
    let mapping = List.combine f_info.args vs |> Var.Map.of_list in
    aux_subst f_info.body mapping

  let available_beta_contr env =
    Var.Map.fold (fun _ finfo acc -> acc + (if finfo.usages = 1 then 1 else 0))
    env.funs 0

  let can_contract v env =

end

let incr_var_usage v env = 
  match v with
  | CPS.Var f -> Env.incr_fun_usage f env
  | _ -> env

let incr_var_apps v env = 
  match v with
  | CPS.Var f -> Env.incr_fun_apps f env
  | _ -> env

let rec count_statistics p env =
  match p with
  | CPS.Ctor(_, vs, v, e) -> 
    List.fold_left (Fun.flip incr_var_usage) env vs
    |> Env.add_fun (v, [], CPS.Halt (CPS.Int 0))
    |> count_statistics e
	| CPS.App(v, vs) -> 
    let env' =env
    |> incr_var_usage v
    |> incr_var_apps v
    in List.fold_left (Fun.flip incr_var_usage) env' vs
	| CPS.Fix(funs, e) -> 
    let env'  = List.fold_left (Fun.flip Env.add_fun) env funs in 
    List.fold_left (fun env (_, _, e) -> count_statistics e env) env' funs
    |> count_statistics e
	| CPS.Switch(v, clauses) -> 
    List.fold_left (fun env (_, body) -> count_statistics body env) env clauses
    |> incr_var_usage v
  | CPS.Halt v -> incr_var_usage v env

let recount p =
  Env.initial |> count_statistics p

let rec dead_variable_elim env p =
  match p with
  | CPS.Ctor(n, vs, v, e)  ->
    let cont = dead_variable_elim env e in
    if Env.get_fun_usage v env = 0 
    then cont
    else CPS.Ctor(n, vs, v, cont)
	| CPS.App _ | CPS.Halt _ -> p
	| CPS.Fix(funs, e) -> 
    let funs' = 
      funs
      |> List.filter (fun (f, _, _) -> Env.get_fun_usage f env > 0)
      |> List.map (fun (f, vars, body) -> (f, vars, dead_variable_elim env body))
    in let rest = dead_variable_elim env e in
    if List.length funs' > 0 then CPS.Fix(funs', rest) else rest
	| CPS.Switch(v, clauses) ->
    CPS.Switch(
      v,
      List.map (fun (vs, e) -> (vs, dead_variable_elim env e)) clauses
    )

let can_beta_contract v env =
  match v with
  | CPS.Var f -> 
    print_endline ("checking betacont for = " ^ f.name ^ (UID.to_string f.uid));
    Env.get_fun_usage f env = 1
  | _ -> false

(* TODO: Prevent infinite inlining in mutually recursive functions. *)
let rec beta_contraction env p =
  match p with
  | CPS.Ctor(n, vs, v, e) -> CPS.Ctor(n, vs, v, beta_contraction env e)
	| CPS.App(CPS.Var f, vs) when Env.get_fun_usage f env = 1 ->
    Env.subst (CPS.Var f) vs env
  | CPS.App _ | CPS.Halt _ -> p
	| CPS.Fix(funs, e) -> 
    let funs' = 
      List.map 
        (fun (f, vars, body) -> (f, vars, beta_contraction env body)) 
        funs
    in let env' = 
      List.fold_left 
        (fun env (f, _, body) -> Env.update_fun_body f body env) 
        env 
        funs' 
    in CPS.Fix(funs', beta_contraction env' e)
	| CPS.Switch(v, clauses) ->
    CPS.Switch(
      v,
      List.map (fun (vs, e) -> (vs, beta_contraction env e)) clauses
    )

let rec contract env p =
  match p with
  | CPS.Ctor(n, vs, v, e) ->
    let e' = contract env e in
    if Env.get_fun_usage v env = 0 
    then e'
    else CPS.Ctor(n, vs, v, e')

	| CPS.App(CPS.Var f, vs) when Env.can_inline f env ->
    Env.subst (CPS.Var f) vs env
  | CPS.App _ | CPS.Halt _ -> p
	| CPS.Fix(funs, e) -> 
    let funs' = 
      List.map 
        (fun (f, vars, body) -> (f, vars, beta_contraction env body)) 
        funs
    in let env' = 
      List.fold_left 
        (fun env (f, _, body) -> Env.update_fun_body f body env) 
        env 
        funs' 
    in CPS.Fix(funs', beta_contraction env' e)
	| CPS.Switch(v, clauses) ->
    CPS.Switch(
      v,
      List.map (fun (vs, e) -> (vs, beta_contraction env e)) clauses
    )

let rec constant_folding limit p =
  print_endline "Doing constant_folding----------------------";
  if limit = 0 then p
  else
    let p1 = beta_contraction (recount p) p in
    let p2 = dead_variable_elim (recount p1) p1 in
    SExpr.pretty_stdout (Lang.CPS.to_sexpr p2);
    if p2 = p then p else constant_folding (limit - 1) p2

let opt_program p = 
  (* Contract.contract p *)
  constant_folding 10 p

  (*
  let env = count_fun_apps p Env.initial in
  Env.print_all_funs env;
  beta_contraction env p
  *)
