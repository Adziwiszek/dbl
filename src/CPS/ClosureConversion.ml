(* This file is part of DBL, released under MIT license.
 * See LICENSE for details.
 *)

open Common

let trv v =
  match v with
  | CPS.Var v -> C.Var v
  | CPS.Int n -> C.Int n
  | CPS.Int64 n -> C.Int64 n
  | CPS.String s -> C.String s
  | CPS.Extern s -> C.Extern s

let trvl = List.map trv

type access =
  | Local
  | Field of int * Var.t
  | Sibling of Var.t * Var.t

let funcs : C.func list ref = ref []

let access rho v k =
  match v with
  | C.Var x ->
    begin match Var.Map.find_opt x rho with
    | Some a -> begin match a with
      | Local -> k v
      | Field(i, env) ->
        let t = Var.fresh () in
        C.Let(t, C.Proj(i, C.Var env), k (C.Var t))
      | Sibling(code, env) ->
        let t = Var.fresh () in
        C.Let(t, C.Tuple([C.Var code; C.Var env]), k (C.Var t))
      end
    | None -> failwith ("access failed, couldn't find access for " ^ (Var.unique_name x))
    end
  | _ -> k v

let rec access_all rho vs k =
  match vs with
  | [] -> k []
  | v :: rest ->
    access rho v (fun v' -> access_all rho rest (fun r -> k (v' :: r)))

let rec cc rho p =
  match p with
	| CPS.Fix(funs, e) ->
    let z = Var.Set.elements (group_fv funs) in
    let inner_env = Var.fresh () in
    let outer_env = Var.fresh () in
    let inner =
      List.mapi (fun i y -> (y, Field(i, inner_env))) z
      @ List.map (fun (f, _, _) -> (f, Sibling(f, inner_env))) funs
    |> List.to_seq |> Var.Map.of_seq in
    List.iter (fun (f, args, b) ->
      let r = List.fold_left (fun r p -> Var.Map.add p Local r) inner args in
      let body = cc r b in
      funcs := { name = f; env = inner_env; args = args; body } :: !funcs)
      funs;
    let outer =
      List.fold_left (fun r (f, _, _) -> Var.Map.add f Local r) rho funs in
    access_all rho (List.map (fun y -> C.Var y) z) (fun zs ->
      C.Let(outer_env, C.Tuple(zs),
        List.fold_right
          (fun (f, _, _) e -> C.Let(f, C.Tuple([C.Var f; C.Var outer_env]), e))
          funs (cc outer e)))

	| CPS.App(v, vs) ->
    access_all rho (trvl (v :: vs)) (fun l ->
      let f = List.hd l and args = List.tl l in
      let code = Var.fresh () and env = Var.fresh () in
      C.Let(code, C.Proj(0, f),
      C.Let(env, C.Proj(1, f),
      C.App(C.Var code, (C.Var env) :: args)))
    )

  | CPS.Ctor(n, vs, v, e) ->
    access_all rho (trvl vs) (fun vs ->
      let e' = cc (Var.Map.add v Local rho) e in
      if List.is_empty vs then
        C.Let(v, C.Value(C.Int n), e')
      else
        C.Let(v, C.Tuple(C.Int n :: vs), e')
    )
	| CPS.Match(v, clauses) ->
    access rho (trv v) (fun v ->
      let x = Var.fresh () in
      C.Let(x, C.Proj(0, C.Var x), C.Switch(C.Var x, List.map (tr_cls rho x) clauses))
    )
  | CPS.Label(v, e) -> C.Label(v, cc (Var.Map.add v Local rho) e)
  | CPS.Mcont(b, (l, vs, ret)) -> 
    access_all rho (trvl (b :: l :: ret :: vs)) (fun args ->
      match args with
      | b :: l :: ret :: vs -> C.Mcont(b, (l, vs, ret))
      | _ -> failwith "internal closure conversion error"
    )
  | CPS.Shift(l, k, b) ->
    access_all rho (trvl (l :: k :: (T.Var b) :: [])) (fun args ->
      match args with
      | l :: k :: (C.Var b) :: [] -> C.Shift(l, k, b)
      | _ -> failwith "internal closure conversion error"
    )
  | CPS.Halt v -> access rho (trv v) (fun v -> C.Halt v)

and tr_cls rho x (vs, e) =
  let rec add_let n vs =
    match vs with
    | [] -> cc rho e
    | v :: vs' ->
      C.Let(v, C.Proj(n, C.Var x), add_let (n + 1) vs')
  in add_let 1 vs

open ClosureSExprPrinter
open SExpr

let convert p =
  prerr_endline "closure conversion";
  let p' = cc Var.Map.empty p in
  List ( List.map tr_fn !funcs ) |> pretty_stdout;
  pretty_stdout (tr_expr p');
  !funcs, p'
