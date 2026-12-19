(* This file is part of DBL, released under MIT license.
 * See LICENSE for details.
 *)

open SExpr
open Syntax

let tr_var x = Sym (Var.unique_name x)

let tr_value v =
  match v with
	| Var v -> tr_var v
	| Int n -> Sym (string_of_int n)
  | Int64 n -> Sym (Int64.to_string n)
	| String s -> Sym (Printf.sprintf "\"%s\"" (String.escaped s))
  | Extern s -> Sym ("Extern: " ^ s)

let rec tr_expr (e : cexp) : SExpr.t =
  match e with
  | Ctor _ -> tr_ctor e
	| App _ -> tr_app e
  | Fix _ -> tr_fn e
	| Match _ -> tr_match e
  | Label _ -> tr_label e
  | Mcont _ -> tr_mcont e
  | Shift _ -> tr_shift e
  | Halt s -> List [Sym "Halt"; tr_value s]

and tr_fn (e : cexp) : SExpr.t =
  let aux_tr_fn x : SExpr.t = 
      let (f, args, body) = x in 
      let tr_args = List.map tr_var args in
      List (Sym "fn" :: tr_var f :: tr_args @ [tr_expr body])
  in
  match e with
  | Fix(fns, c) -> 
      List ( Sym "fix" :: List.map aux_tr_fn fns @ [tr_expr c] )
  | _ -> failwith "tr_fn: Fix expected"

and tr_app e =
  match e with
  | App(v, args) -> List ( Sym "app" :: tr_value v :: List.map tr_value args)
  | _ -> failwith "tr_app: App expected"

and tr_ctor e =
  match e with
  | Ctor(n, vs, v, c) -> List ( Sym "ctor" :: tr_var v :: Num n :: List.map tr_value vs @ [tr_expr c] )
  | _ -> tr_expr e

and tr_match e =
  let aux_tr_cls cls = 
    let (vars, e) = cls in
    List ( List.map tr_var vars @ [tr_expr e] )
  in
  match e with
  | Match(v, cls) ->
    List ( Sym "match" :: tr_value v :: List.map aux_tr_cls cls )
  | _ -> tr_expr e

and tr_label e =
  match e with
  | Label(v, e) -> List [ Sym "label"; tr_var v; tr_expr e ]
  | _ -> tr_expr e

and tr_mcont e =
  match e with
  | Mcont(v, delim) -> List [ Sym "mcont"; tr_delim delim ]
  | _ -> tr_expr e

and tr_delim (label, delim_vals, ret_var) =
  List ([ Sym "delim"; tr_value label; tr_value ret_var ] @ 
        List.map tr_value delim_vals)

and tr_shift e =
  match e with
  | Shift(label, k, body_var) ->
    List [ Sym "shift"; tr_value label; tr_value k; tr_var body_var ]
  | _ -> tr_expr e

let tr_program p = 
  print_endline "---------- CPS Sexpr ----------";
  tr_expr p
