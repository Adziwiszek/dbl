(* This file is part of DBL, released under MIT license.
 * See LICENSE for details.
 *)

open Common

let cps_conversion_error err_msg = failwith ("Internal CPS conversion error: " ^ err_msg)

let convert_lit (l : S.lit) : T.value =
  match l with
  | S.LNum n -> T.Int n
  | S.LStr s -> T.String s
  | S.LNum64 n -> T.Int64 n

(** Right now used to convert values for ADT constructors.
    Doesn't use continuation on the value, just rawdogs it into CPS
*)
let convert_value (v : S.value) : T.value =
  match v with
  | S.VVar v -> T.Var v
  | S.VLit l -> convert_lit l
  | S.VExtern s -> T.Extern s

type cont = CVal of T.value | CFun of (T.value -> T.cexp)

let apply k v =
  match k with
  | CVal x -> T.App(x, [v])
  | CFun f -> f v

let (let+) k f =
  match k with
  | CVal x -> f x
  | CFun g ->
    let w = Var.fresh () in
    let x = Var.fresh () in
    T.Fix([(w, [x], g (T.Var x))], f (T.Var w))

let rec tr_expr (e : S.expr) (c : cont) : T.program =
  match e with
  | S.EValue v -> tr_value v c

  | S.ELet(x, e1, e2) -> 
    (* Classic trick, we turn `let x = e1 in e2` into `(fun x -> e2) e1` *)
    tr_expr e1 (CFun (fun v ->
      (* Variable for function `(fun x -> e2)` *)
      let f = Var.fresh () in
      (* Create `(fun x -> e2)` ad hoc and immediately apply it to e1 *)
      T.Fix([(f, [x], tr_expr e2 c)], (T.App((T.Var f), [v])))
    ))

  | S.ELetRec(fns, e)->
    let tr_def (f, rhs) =
      match rhs with
      | S.EFn(x, body) -> tr_fun f [x] body
      | _ ->
        cps_conversion_error "let rec: right-hand side must be a function"
    in
    T.Fix(List.map tr_def fns, tr_expr e c)

  | S.EFn(v, e) ->
    (* Variable that this function is bound to in the continuation *)
    let f = Var.fresh () in
    T.Fix([tr_fun f [v] e], apply c (T.Var f))

  (* Function f applied to value v TODO: good description *)
  | S.EApp(f, v) ->
    tr_expr f (CFun (fun v' ->
      let+ k' = c in
      T.App(v', [k'; convert_value v])))

  | S.ECtor(n, values) -> 
    let v = Var.fresh() in
    (* TODO: idk if this is 100% correct way to convert values.
     Right now can't think of anything else. *)
    let converted_values = List.map convert_value values in
    T.Ctor(n, converted_values, v, apply c (T.Var v))

  | S.EMatch(v, clauses) -> 
    tr_value v (CFun (fun v_cps -> 
      (* Create a function k that represents rest of the computation *)
      let k = Var.fresh () in
      let x = Var.fresh () in
      let c_as_fun = (k, [x], apply c (T.Var x)) in
      (* Translate the clauses *)
      let tr_clause = fun (vars, e) -> 
        (**)
        (vars, tr_expr e (CFun (fun e_cps -> T.App(T.Var k, [e_cps])))) in
      let cps_clauses = List.map tr_clause clauses in

      T.Fix([c_as_fun], T.Match(v_cps, cps_clauses))
    ))

  (* Algebraic effects will be handled during runtime. *)
  | S.ELabel(var, e) ->
    T.Label(var, tr_expr e c)

  | S.EShift(label, xs, v, e) ->
    let+ k' = c in
    let f = Var.fresh () in
    T.Fix([tr_fun f (v :: xs) e],
      T.Shift(
        convert_value label,
        k',
        f
      )
    )

  | S.EReset(label, vs, body, ret_v, ret_e) ->
    tr_expr body (CFun (fun v ->
      let f = Var.fresh () in
      let delim = (convert_value label, List.map convert_value vs, (T.Var f)) in
      T.Fix([tr_fun f [ret_v] ret_e], T.Mcont(v, delim))
    ))

  | S.ERepl _ | S.EReplExpr _ ->
      cps_conversion_error "Can't translate REPL commands (ERepl | EReplExpr)"

and tr_fun f vs e =
  let cont_var = Var.fresh () in
  ( f
  , cont_var :: vs
  , tr_expr e (CVal (T.Var cont_var))
  )

and tr_value (v : S.value) (c : cont) =
  match v with
  | S.VVar v -> apply c (T.Var v) 
  | S.VLit l -> tr_lit l c
  | S.VExtern s -> apply c (T.Extern s)

and tr_lit (l : S.lit) (c : cont) =
  match l with
  | S.LNum n -> apply c (T.Int n)
  | S.LStr s -> apply c (T.String s) 
  | S.LNum64 n -> apply c (T.Int64 n)


let init_cont v = T.Halt v

let tr_program p =
  tr_expr p (CFun init_cont)
