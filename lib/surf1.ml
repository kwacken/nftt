open Location
open Surf

(* type pat = *)
(*   | PAVar of id *)
(* [@@deriving show] *)


type expr =
  | E_Const  of const * loc
  | E_Var    of id
  | E_Bind   of id * expr * expr
  | E_Abs    of quant * id * expr
  | E_App    of expr * expr
  | E_Unary  of u_op * expr
  | E_Binary of b_op * expr * expr
  | E_Hole   of loc
[@@deriving show]

type prog = expr
[@@deriving show]

