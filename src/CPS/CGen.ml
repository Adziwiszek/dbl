(* This file is part of DBL, released under MIT license.
 * See LICENSE for details.
 *)

open ClosureLang

let emit = Printf.sprintf

let rec gc p =
  match p with
  (*| Let(v, Tuple [], e) -> gc e*)
  | Let(v, se, e) ->
    let pre, post = gs se in
    emit "%s\nValue %s = %s;\n%s" pre (Var.comp_name v) post (gc e)
  | App(v, vs) ->
    emit "\n%s(%s);\n" (uv v) (uvs vs)
  | Switch(v, cexps) -> failwith "gen switch not implemented"
  | Label(v, e) -> failwith "gen label not implemented"
  | Mcont(v, d) -> failwith "gen mcont not implemented"
  | Shift _ -> failwith "gen shift not implemented"
  | Halt v -> emit "PRINT_VAL(%s);" (uv v)

and gs = function
  | Tuple vs -> "", emit "ALLOC_TUPLE(%s)" (uvs vs)
  | Proj(i, v) -> "", emit "ACCESS(%s, %d)" (uv v) i
  | Value v -> "", gv v

and uv = function
  | Var v -> emit "%s" (Var.comp_name v)
  | Int n -> emit "%d" n
  (*| Int64 n -> emit "ALLOC_INT64(%d)" n*)
  | String s -> emit "%s" s
  | Extern s -> emit "%s" s

and uvs = function
  | [] -> ""
  | v :: [] -> emit "%s" (uv v)
  | v :: vs -> emit "%s, %s" (uv v) (uvs vs)

and arg_vs = function
  | [] -> ""
  | v :: [] -> emit "Value %s" (uv v)
  | v :: vs -> emit "Value %s, %s" (uv v) (uvs vs)

and gv = function
  | Var v -> emit "ALLOC_VAR(%s)" (Var.comp_name v)
  | Int n -> emit "ALLOC_INT(%d)" n
  (*| Int64 n -> emit "ALLOC_INT64(%d)" n*)
  | String s -> emit "ALLOC_STR(%s)" s
  | Extern s -> emit "%s" s

let gen_fun {name; args; body; env} =
  emit "void %s(%s) {\n%s\n}\n"
    (Var.comp_name name)
    (List.map (fun v -> Var v) args |> arg_vs)
    (gc body)

let top = {|
#include <stdio.h>
#include <stdlib.h>
#include <stdint.h>

typedef intptr_t Value;

#define ACCESS
#define ALLOC_TUPLE
#define ALLOC_INT
#define PRINT_VAL

#define dbl_some_extern
#define dbl_printStrLn
#define dbl_intToString
|}

let gen (funs, p) =
  print_endline "Generating C code";
  let rec aux funs =
    match funs with
    | [] -> ""
    | f :: fns -> emit "%s\n%s" (gen_fun f) (aux fns)
  in
  let toplevel_defs = aux funs in
  emit "%s\n%s\nint main() {\n%s\n}" top toplevel_defs (gc p)
