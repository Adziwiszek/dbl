(* This file is part of DBL, released under MIT license.
 * See LICENSE for details.
 *)

(** This modules performs:
  - Beta contraction
  - Dead variable elimination
*)
val contract : Lang.CPS.program -> Lang.CPS.program
