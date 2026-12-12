(* This file is part of DBL, released under MIT license.
 * See LICENSE for details.
 *)

open Common

let report_error fmt =
  Printf.ksprintf (fun msg -> failwith ("Internal Contract error! " ^ msg)) fmt

type finfo = CPS.var * CPS.var list * CPS.cexp

(* TODO: Currently this analysis is performed for each function. 
 It should be made more efficient and run only once in each recount. *)
let rec fv (cexp : CPS.cexp) : Var.Set.t =
  let of_val = function CPS.Var x -> Var.Set.singleton x | _ -> Var.Set.empty in
  let of_vals vs =
    List.fold_left (fun s v -> Var.Set.union s (of_val v)) Var.Set.empty vs in
  match cexp with
  | CPS.Ctor(_, vs, v, k) ->
    Var.Set.union (of_vals vs) (Var.Set.remove v (fv k))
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
  | CPS.Label(x, e) -> Var.Set.(diff (fv e) (singleton x))
  | CPS.Shift0(_, vars, cont_var, body) ->
    Var.Set.(union (of_list vars) (singleton cont_var) |> diff (fv body))
  | CPS.Reset0(_, _, body, (x, ret), cont) ->
    let fv_ret = Var.Set.(diff (fv ret) (singleton x)) in  
    Var.Set.(union fv_ret (fv body) |> union (fv cont))


(**
   Environment for contraction optimizations.
 *)
module Env : sig
  type t

  type info =
    | FunInfo of
      { args : CPS.var list
      ; body : CPS.cexp option ref
      ; selfRec : bool
      }
    | CtorInfo
    | LabelInfo
  type t' = { info : info; usages : int; calls : int }

  val initial : t

  val add_ctor : CPS.var -> t -> t
  val add_fun  : finfo -> t -> t
  val add_label  : CPS.var -> t -> t

  val call : CPS.var -> t -> t
  val callV : CPS.value -> t -> t
  val called : CPS.var -> t -> int

  val use : CPS.var -> t -> t
  val useV : CPS.value -> t -> t
  val used : CPS.var -> t -> int

  val update_fun_body : CPS.var -> CPS.cexp option -> t -> unit

  val print_all_funs : t -> unit

  val find : CPS.var -> t -> t' option

  val can_inline : CPS.var -> t -> bool
end = struct
  type info =
    | FunInfo of
      { args : CPS.var list
      ; body : CPS.cexp option ref
      ; selfRec : bool
      }
    | CtorInfo
    | LabelInfo
  type t' = { info : info; usages : int; calls : int }

  type t = t' Var.Map.t

  let initial = Var.Map.empty
  let find = Var.Map.find_opt

  let add_ctor var env =
    Var.Map.add var { info = CtorInfo; usages = 0; calls = 0 } env
  let add_label var env =
    Var.Map.add var { info = LabelInfo; usages = 0; calls = 0 } env

  let add_fun (f, vs, body) env = 
    let body_fv = fv body in
    Var.Map.add f 
      { usages = 0
      ; calls = 0
      ; info =
        (FunInfo 
        { args = vs
        ; body = ref (Some body)
        (* TODO: check recursion during count_statistics *)
        ; selfRec = Var.Set.find_opt f body_fv |> Option.is_some
        })
      }
      env

  let update var env f =
    match Var.Map.find_opt var env with
    | None -> env
    | Some i -> Var.Map.update var (Option.map f) env

  let call var env =
    update var env (fun i -> { i with calls = i.calls + 1 })

  let use var env =
    update var env (fun i -> { i with usages = i.usages + 1 })

  let useV v env =
    match v with
    | CPS.Var var -> use var env
    | _ -> env

  let callV v env =
    match v with
    | CPS.Var var -> call var env
    | _ -> env

  let get var env f =
    match Var.Map.find_opt var env with
    | Some i -> f i
    | None -> report_error "Variable %s not found!" (Var.unique_name var)

  let called var env =
    get var env (fun i -> i.calls)

  let used var env =
    get var env (fun i -> i.usages)

  let update_fun_body f body env =
    match Var.Map.find_opt f env with
    | Some { info = FunInfo { body=b; _ }; _ } -> b := body
    | _ -> ()

  let print_all_funs env =
    Var.Map.iter (fun f info -> 
      print_endline 
        ("Function " ^ (Var.unique_name f) ^ " used " 
        ^ (string_of_int info.usages) ^ " times | Applied "
        ^ (string_of_int info.calls) ^ " times.")
    ) env

  (**
     Checks whether a function can be safely inlined. It must be used exactly
     once and if a function f will be inlined it can't call itself.
   *)
  let can_inline v env =
    match Var.Map.find_opt v env with
    | Some { info = FunInfo {selfRec; _ } ; calls; usages } ->
      not selfRec && calls = 1 && usages = 1
    | _ -> false
end

let use_vals vs env = List.fold_left (fun acc v -> Env.useV v acc) env vs
let use_vars vs env = List.fold_left (fun acc v -> Env.use v acc) env vs

(**
   Collects statistics about the prograp p into the env.
 *)
let rec count_statistics p env =
  match p with
  | CPS.Ctor(_, vs, v, e) -> 
    List.fold_left (Fun.flip Env.useV) env vs
    |> Env.add_ctor v
    |> count_statistics e
	| CPS.App(v, vs) -> 
    let env' = env
    |> Env.useV v
    |> Env.callV v
    in List.fold_left (Fun.flip Env.useV) env' vs
	| CPS.Fix(funs, e) -> 
    let env' = List.fold_left (Fun.flip Env.add_fun) env funs in 
    List.fold_left (fun env (_, _, e) -> count_statistics e env) env' funs
    |> count_statistics e
	| CPS.Match(v, clauses) -> 
    List.fold_left (fun env (_, body) -> count_statistics body env) env clauses
    |> Env.useV v
  | CPS.Label(x, cont) -> Env.add_label x env |> count_statistics cont
  | CPS.Shift0(v, _, _, body) ->
    Env.useV v env (* |> use_vars vars *) |> count_statistics body
  | CPS.Reset0(v, _, body, (x, ret), cont) ->
    Env.useV v env
    |> count_statistics body
    |> count_statistics ret
    |> count_statistics cont
  | CPS.Halt v -> Env.useV v env

(**
   Performs dead variable elimination, eliminates variables that are not used
   or called anywhere in the program.
 *)
let rec dead_variable_elim env p =
  match p with
  | CPS.Ctor(n, vs, v, e)  ->
    let cont = dead_variable_elim env e in
    if Env.used v env = 0 
    then cont
    else CPS.Ctor(n, vs, v, cont)

	| CPS.App _ | CPS.Halt _ -> p

	| CPS.Fix(funs, e) ->
    let e' = dead_variable_elim env e in
    let funs = List.map (fun (f, vars, body) -> (f, vars, dead_variable_elim env body)) funs in
    (* TODO: abstract this analysis to some other place *)
    let rec grow live =
      let live' =
        List.fold_left (fun acc (f, _, b) ->
          if Var.Set.mem f acc then Var.Set.union acc (fv b) else acc) live funs in
      if Var.Set.equal live live' then live else grow live' in
    let live = grow (fv e') in
    begin match List.filter (fun (f, _, _) -> Var.Set.mem f live) funs with
    | [] -> e'
    | funs' -> CPS.Fix(funs', e')
    end

	| CPS.Match(v, clauses) ->
    CPS.Match(
      v,
      List.map (fun (vs, e) -> (vs, dead_variable_elim env e)) clauses
    )

  | CPS.Label(x, cont) ->
    let cont' = dead_variable_elim env cont in
    if Env.used x env = 0
    then cont'
    else CPS.Label(x, cont')

  | CPS.Shift0(v, vs, cont, body) ->
    CPS.Shift0(v, vs, cont, dead_variable_elim env body)

  | CPS.Reset0(v, vs, body, (x, ret), cont) ->
    CPS.Reset0(
      v,
      vs,
      dead_variable_elim env body,
      (x, dead_variable_elim env ret),
      dead_variable_elim env cont
    )

let remap_var remap v =
  match Var.Map.find_opt v remap with
  | None -> CPS.Var v
  | Some v' -> v'

let remap_val remap v =
  match v with
  | CPS.Var v -> remap_var remap v
  | _ -> v

let remap_vals remap = List.map (remap_val remap)

let update_remap vars vals remap =
  List.combine vars vals |> 
  List.fold_left (fun remap (var, value) -> Var.Map.add var value remap) remap

let var_of_val = function
  | CPS.Var f -> f
  | _ -> report_error "Expected var!"

let val_is_var = function
  | CPS.Var _ -> true
  | _ -> false

let val_eq a b =
  match a, b with
  | CPS.Var v, CPS.Var w -> Var.equal v w
  | CPS.Int n, CPS.Int m -> n = m
  | CPS.Int64 n, CPS.Int64 m -> n = m
  | CPS.String s, CPS.String t -> String.equal s t
  | CPS.Extern s, CPS.Extern t -> String.equal s t
  | _ -> false
let vals_eq = List.for_all2 val_eq

let rec resolve remap v =
  match v with
  | CPS.Var x ->
    begin match Var.Map.find_opt x remap with
    | Some v' -> resolve remap v'
    | None -> v
    end
  | _ -> v

let aux_eta_reduce (f, args, body) remap env =
  match body with
  | CPS.App((CPS.Var g), args')
    when vals_eq (List.map (fun f -> CPS.Var f) args) args'
      && not (List.mem g args) ->
    begin match resolve remap (CPS.Var g) with
    | CPS.Var g' when Var.equal g' f || Env.can_inline g' env -> None
    | target -> Some (Var.Map.add f target remap)
    end
  | _ -> None

let eta_reduce funs remap env =
  let rec aux funs remap acc =
    match funs with
    | [] -> remap, acc
    | f :: fs ->
      begin match aux_eta_reduce f remap env with
      | None -> aux fs remap (f :: acc)
      | Some remap -> aux fs remap acc
      end
  in aux funs remap []

(**
   Beta contraction is the beta expansion of function that are called only
   once.
 *)
let rec beta_contraction env p remap =
  match p with
  | CPS.Ctor(n, vs, v, e) ->
    CPS.Ctor(n, remap_vals remap vs, v, beta_contraction env e remap)

	| CPS.App(CPS.Var f, vs) when Env.can_inline f env ->
    let vs' = remap_vals remap vs in
    begin match Env.find f env with
    | Some { info = FunInfo { body = { contents = Some b }; args; _}; _ } ->
      beta_contraction env b (update_remap args vs' remap)
    | _ -> CPS.App(CPS.Var f, vs')
    end

  | CPS.App(v, vs) -> CPS.App(remap_val remap v, remap_vals remap vs)

  | CPS.Halt v -> CPS.Halt (remap_val remap v)

	| CPS.Fix(funs, e) -> 
    (* Eta reduction - do this in another run *)
    let remap, funs = eta_reduce funs remap env in
    (* Filter unused functions and optimize the ones that will be left *)
    let funs = 
      funs
      (* Don't optimize functions that will be inlined. Their bodies
       will be optimized at their call sites. *)
      |> List.filter (fun (f, _, _) -> not (Env.can_inline f env))
      |> List.map (fun (f, vars, body) -> 
          (f, vars, beta_contraction env body remap))
    in
    let e' = beta_contraction env e remap in
    begin match funs with
    | [] -> e'
    | _ -> CPS.Fix(funs, e')
    end

	| CPS.Match(v, clauses) ->
    CPS.Match(
      remap_val remap v,
      List.map (fun (vs, e) -> (vs, beta_contraction env e remap)) clauses
    )

  | CPS.Label(x, cont) -> CPS.Label(x, beta_contraction env cont remap)

  | CPS.Shift0(v, vs, cont, body) ->
    CPS.Shift0(v, vs, cont, beta_contraction env body remap)

  | CPS.Reset0(v, vs, body, (x, ret), cont) ->
    CPS.Reset0(
      v,
      remap_vals remap vs,
      beta_contraction env body remap,
      (x, beta_contraction env ret remap),
      beta_contraction env cont remap
    )


(**
  Constant propagation in the CPS program.
 *)
let rec const_prop env p = p

let recount p =
  Env.initial |> count_statistics p

let check_scoped p =
  let free = fv p in
  if not (Var.Set.is_empty free) then
    report_error "Unbound variables after pass: %s"
      (String.concat ", " (List.map Var.unique_name (Var.Set.elements free)))

let rec constant_folding limit p =
  if limit = 0 then p
  else
    let _ = check_scoped p in
    let p1 = beta_contraction (recount p) p Var.Map.empty in
    let p2 = dead_variable_elim (recount p1) p1 in
    SExpr.pretty_stdout (Lang.CPS.to_sexpr p2);
    check_scoped p2;
    (* recount p2 |> Env.print_all_funs;*)
    if p2 = p then p else constant_folding (limit - 1) p2

let opt_program p = 
  (* Contract.contract p *)
  constant_folding 10 p
