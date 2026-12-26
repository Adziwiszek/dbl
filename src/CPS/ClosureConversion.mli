(* This file is part of DBL, released under MIT license.
 * See LICENSE for details.
 *)

(** Performs closure conversion *)
val convert : Lang.CPS.cexp -> ClosureLang.cexp * ClosureLang.func list
