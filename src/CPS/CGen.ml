(* This file is part of DBL, released under MIT license.
 * See LICENSE for details.
 *)

open ClosureLang

let emit = Printf.sprintf
let toplevel : string ref = ref ""

let rec gc p =
  match p with
  | Let(v, Tuple [], e) -> gc (Let(v, Value(Int 0), e))
  | Let(v, se, e) ->
    let pre, post = gs se in
    emit "%s\nValue %s = %s;\n%s" pre (Var.comp_name v) post (gc e)
  | App(v, vs) ->
    emit "\nINVOKE(%s, %d, %s);\n" (uv v) (List.length vs) (uvs vs)
  | Switch(v, cexps) -> failwith "gen switch not implemented"
  | Label(v, e) -> failwith "gen label not implemented"
  | Mcont(v, d) -> failwith "gen mcont not implemented"
  | Shift _ -> failwith "gen shift not implemented"
  | Halt v -> emit "\nPRINT_VAL(%s);\n" (uv v)

and gs = function
  | Tuple vs -> "", emit "(Value)alloc_tuple(%d, %s)" (List.length vs) (uvs vs)
  | Proj(i, v) -> "", emit "FIELD(%s, %d)" (uv v) i
  | Value v -> "", gv v

and uv = function
  | Var v -> emit "%s" (Var.comp_name v)
  | Int n -> emit "MKINT(%d)" n
  | Int64 n -> emit "%Ld" n
  | String s -> emit "%s" s
  | Extern s -> emit "%s" s

and uvs = function
  | [] -> ""
  | v :: [] -> emit "%s" (uv v)
  | v :: vs -> emit "%s, %s" (uv v) (uvs vs)

and arg_vs = function
  | [] -> ""
  | v :: [] -> emit "Value %s" (uv v)
  | v :: vs -> emit "Value %s, %s" (uv v) (arg_vs vs)

and gv = function
  | Var v -> emit "ALLOC_VAR(%s)" (Var.comp_name v)
  | Int n -> emit "MKINT(%d)" n
  | Int64 n -> emit "MKINT64(%Ld)" n
  | String s -> emit "ALLOC_STR(%s)" s
  | Extern s -> emit "%s" s

let gen_ass vs =
  let rec aux vs i =
    match vs with
    | [] -> ""
    | v :: vs' -> emit "Value %s = R[%d];\n%s" (Var.comp_name v) i (aux vs' (i+1))
  in aux vs 0

let pfun name = emit "printf(\"Running function %s\\n\");" (Var.comp_name name)

let gen_fun {name; args; body; env} =
  let fun_dec = emit "void %s()" (Var.comp_name name) in
  toplevel := emit "%s\n%s;" !toplevel fun_dec;
  emit "%s {\n%s\n%s\n%s\n}\n"  fun_dec (pfun name) (gen_ass args) (gc body)

let top = {|
#include <stdio.h>
#include <stdlib.h>
#include <stdarg.h>
#include <stdint.h>
#include <string.h>

typedef intptr_t Value;
typedef void (*Code)(void);

Value R[32] = {};
Code next = NULL;

#define DEBUG
void printR(int n) {
  for(int i = 0; i < n; i++) {
    printf("R[%d] = %lld, ", i, R[i]);
  }
  printf("\n");
}

#define FIELD(v, i) (((Value *)(v))[i])
#define MKINT(n) ((Value)(((uintptr_t)(n) << 1) | 1))
#define INTVAL(v) ((intptr_t)((v) >> 1))
#define IS_INT(v) ((v) & 1)
#define MKINT64(n) ((Value)(int64_t)(n))
#define INT64VAL(v) ((int64_t)(v))
#define PRINT_VAL(v)                                                           \
  do {                                                                         \
    if (IS_INT(v)) {                                                           \
      printf("%lld\n", (long long)INTVAL(v));                                  \
    } else {                                                                   \
      printf("%lld\n", (long long)INT64VAL(v));                                \
    }                                                                          \
    next = NULL;                                                               \
    printf("FINISHED PROGRAM\n");                                              \
  } while (0)

Value* alloc_tuple(int n, ...) {
  va_list args;
  Value *r = (Value*)malloc(n * sizeof(Value));
  va_start(args, n);
  for(int i = 0; i < n; i++) {
    r[i] = va_arg(args, Value);
  }
  va_end(args);
  return r;
}

void invoke(Code f, int n, ...) {
  va_list args;

  if (n < 0 || n > 32) {
    fprintf(stderr, "invalid number of invocation arguments: %d\\n", n);
    abort();
  }

  va_start(args, n);
  for(int i = 0; i < n; i++) {
    R[i] = va_arg(args, Value);
  }
  va_end(args);

  next = f;
}
#define INVOKE(f, n, ...) invoke((Code)(uintptr_t)(f), n, __VA_ARGS__)

void run(void) {
  while(next) {
#ifdef DEBUG
    printR(5);
#endif
    Code f = next;
    next = NULL;
    f();
  }
}

static void return_value(Value continuation, Value result) {
  Value code = FIELD(continuation, 0);
  INVOKE(code, 2, continuation, result);
}

#define MKEXTERN(name, code)                                                   \
  void name##_code(void){printf("Running %s\n", #name);code}                                                 \
                                                                               \
  Value name[2] = {                                                            \
    (Value)(uintptr_t)&name##_code,                                            \
    0                                                                          \
  };

MKEXTERN(dbl_intToString, {
  char buffer[32];
  snprintf(buffer, sizeof(buffer), "%lld", (long long)INTVAL(R[2]));
  return_value(R[1], (Value)(uintptr_t)strdup(buffer));
})

MKEXTERN(dbl_printStrLn, {
  char *s = (char*)R[2];
  printf("%s\n", s);
  return_value(R[1], 0);
})

MKEXTERN(add2, {
  Value closure = R[0];
  Value env = FIELD(closure, 1);
  Value x = FIELD(env, 0);
  Value y = R[2];
  return_value(R[1], MKINT(INTVAL(x) + INTVAL(y)));
})

MKEXTERN(dbl_addInt, {
  Value k = R[1];
  Value k_code = FIELD(k, 0);
  Value x = R[2];

  Value env = (Value)alloc_tuple(1, x);
  Value partial = (Value)alloc_tuple(2, FIELD(add2, 0), env);

  return_value(R[1], partial);
  // INVOKE(k_code, 2, k, partial);
})
|}

let gen (funs, p) =
  print_endline "Generating C code";
  let rec aux funs =
    match funs with
    | [] -> ""
    | f :: fns -> emit "%s\n%s" (gen_fun f) (aux fns)
  in
  let toplevel_defs = aux funs in
  emit "%s\n%s\n\n%s\nint main() {\nnext = NULL;\n%s\nrun();\nreturn 0;\n}" top !toplevel toplevel_defs (gc p)
