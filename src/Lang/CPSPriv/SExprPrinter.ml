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
  | Label(x, body) ->
    List [ Sym "label"; tr_var x; tr_expr body ]
  | Shift0(v, xs, k, body) ->
    List [
      Sym "shift";
      tr_value v;
      List (List.map tr_var xs);
      tr_var k;
      tr_expr body
    ]
  | Reset0(v, vs, body, (x, ret), rest) ->
    List [
      Sym "reset";
      tr_value v;
      List (List.map tr_value vs);
      tr_expr body;
      tr_var x;
      tr_expr ret;
      tr_expr rest
    ]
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

let tr_program p = 
  print_endline "---------- CPS Sexpr ----------";
  tr_expr p
