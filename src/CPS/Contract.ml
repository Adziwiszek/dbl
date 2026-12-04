(* This file is part of DBL, released under MIT license.
 * See LICENSE for details.
 *)

open Common

type info =
  | FunInfo of 
    { args : CPS.var list
    ; body : CPS.cexp option ref
    ; selfRec : bool
    }

type env_t = { info: info; used: int ref; called: int ref }
type t = env_t Var.Map.t 

let report_error fmt =
  Printf.ksprintf (fun msg -> failwith ("Internal Contract error! " ^ msg)) fmt

let initial = Var.Map.empty
let find v env =
  match Var.Map.find_opt v env with
  | Some v -> v
  | None -> report_error "Variable %s not found" (Var.unique_name v)
let enter = Var.Map.add

let use' op env = function
  | CPS.Var v | CPS.Label v -> (find v env).used |> op
  | _ -> report_error "Can't use this value."
let use = use' incr
let useLess = use' decr
let useD d = use' (fun u -> u := !u + d)
let usedOnce env v = use' (fun u -> !u = 1)
let used = use' (fun u -> !u > 0)

let app' op env = function
  | CPS.Var v | CPS.Label v -> (find v env).called |> op
  | _ -> report_error "Can't use this value."
let app = app' incr
let appLess = app' decr
let appD d = app' (fun c -> c := !c + d)

let call' op env = function
  | CPS.Var v -> (find v env).called |> op
  | _ -> report_error "Can't use this value."
let call = call' incr
let callLess = call' decr
let called = call' (fun c -> !c > 0)

let rec cexp_calls_var cexp v =
  match cexp with
  | CPS.App(Var v', _) -> Var.equal v' v
  | CPS.App _ -> false
  | CPS.Fix(funs, e) ->
    List.exists (fun (_, _, b) -> cexp_calls_var b v) funs ||
    cexp_calls_var e v
  | CPS.Switch(_, cls) -> List.exists (fun (_, b) -> cexp_calls_var b v) cls
  | CPS.Ctor(_, _, _, e) -> cexp_calls_var e v
  | CPS.Halt _ -> false

(**
  Add function definition to the env
 *)
let enterFN env (f, vs, e) =
  let info =
    { used = ref 0
    ; called = ref 0
    ; info = FunInfo
      { args = vs
      ; body = ref (Some e)
      ; selfRec = cexp_calls_var e f
      }
    }
  in enter f info env

(* TODO: add checking if function will drop arguments *)
let checkFN env (f, vs, e) = env

let rec count_data p env =
  match p with
  | CPS.Ctor(_, vs, v, e) ->
    List.iter (use env) vs;
    count_data e env
	| CPS.App(v, vs) ->
    call env v;
    List.iter (use env) vs; env
	| CPS.Fix(funs, e) ->
    let env1 = List.fold_left enterFN env funs in
    let env2 = List.fold_left rec_count_body env1 funs in 
    let env3 = count_data e env2 in
    List.fold_left checkFN env3 funs
    (* TODO: check if function is escaping (used <> called)
       if so then don't drop args *)
  | CPS.Switch(v, cls) ->
    use env v;
    List.fold_left (fun env (_, e) -> count_data e env) env cls
  | CPS.Halt v ->
    use env v; env

  (** Helper function to count statistics inside of function bodies. *)
and rec_count_body env (_, _, body) = count_data body env

let census delta env cexp =
  let rec aux cexp =
    match cexp with
    | CPS.Fix(funs, e) ->
        List.iter (fun (_, _, b) -> aux b) funs;
        aux e
    | CPS.App(v, vs) ->
        appD delta env v;
        List.iter (useD delta env) vs
    | CPS.Ctor(n, vs, v, e) ->
        List.iter (useD delta env) vs;
        aux e
    | CPS.Switch(v, cls) ->
        appD delta env v;
        List.iter (fun (_, e) -> aux e) cls
    | CPS.Halt v -> useD delta env v
         
  in aux cexp

let rec g cexp env =
  match cexp with
  | CPS.App(f, vs) ->
    let trybeta f_var =
      begin match Var.Map.find_opt f_var env with
      | None -> cexp
      | Some { used = u; called = c; info } ->
        begin match info with
        | FunInfo { args; body; _ } when !c = 1 ->
          begin match !body with
          | Some b ->
            callLess env f;
            List.iter (useLess env) vs;
            body := None;
            g b env
          | None -> cexp
          end
        | _ -> cexp
        end
      end
    in
    begin match f with
    | CPS.Var f_var -> trybeta f_var
    | _ -> cexp
    end

  | CPS.Fix(funs, e) ->
    let e' = g e env in
    let funs' = opt_fix_funs funs env in
    CPS.Fix(funs', e')

  | CPS.Ctor(n, vs, v, e) ->
    CPS.Ctor(n, vs, v, g e env)

  | CPS.Switch(v, cls) ->
    CPS.Switch(v, List.map (fun (vs, e) -> (vs, g e env)) cls)

  | CPS.Halt _ -> cexp

  (** Performs contraction on a function definition. Returns an option
      with a function, if it will be kept. *)
and contract_fun env (f, vs, b) =
  let { used; called; info; _ } = find f env in 
  let FunInfo { args; body; selfRec } = info in
  match !called, !used with
  (* Function is not called nor used anywhere so we just update the 
   statistics of variables that are used inside of it. *)
  | 0, 0 -> census (-1) env b; None 
  (* Function is applied exactly once and that means that it will
   get inlined (if it's not used in itself) *)
  | 1, 0 when not selfRec ->
    if Option.is_some !body then census (-1) env b; None
  | _ ->
    begin match !body with
    | None -> None
    | Some _ ->
      if !called = 0 && !used = 0
      then (census (-1) env b; None)
      else (body := None; Some (f, vs, g b env))
    end

  (**
    Helper function for optimizing function definitions in Fix.
    Performs dead variable elimination, removes all definitions
    that have 1 or 0 uses (0 uses -> unused, 1 use -> it will be inlined).
   *)
and opt_fix_funs funs env =
  List.filter (fun (f, _, _) -> !((find f env).used) > 1) 
  funs


let contract p =
  g p (count_data p initial)
