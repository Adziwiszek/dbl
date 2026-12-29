(* This file is part of DBL, released under MIT license.
 * See LICENSE for details.
 *)

open SExpr
open ClosureLang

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
  | Let _ -> tr_let e
	| App _ -> tr_app e
  | Switch _ -> tr_switch e
  | Label _ -> tr_label e
  | Mcont _ -> tr_mcont e
  | Shift _ -> tr_shift e
  | Halt s -> List [Sym "Halt"; tr_value s]

and tr_let e =
  match e with
  | Let(v, se, e) ->
    List ( Sym "let" :: tr_var v :: tr_se se :: [tr_expr e])
  | _ -> tr_expr e

and tr_se se =
  match se with
  | Tuple vs -> List ( Sym "tuple" :: List.map tr_value vs )
  | Proj(i, v) -> List ( Sym "proj" :: Sym (string_of_int i) :: [tr_value v])
  | Value v -> tr_value v

and tr_fn {name;args;body;env} =
  List ( Sym "fn" :: (List (Sym "env" :: [tr_var env])) :: tr_var name :: List.map tr_var args @ [tr_expr body] )

and tr_app e =
  match e with
  | App(v, args) -> List ( Sym "app" :: tr_value v :: List.map tr_value args)
  | _ -> failwith "tr_app: App expected"

and tr_switch e =
  match e with
  | Switch(v, cls) ->
    List ( Sym "switch" :: tr_value v :: List.map tr_expr cls )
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
