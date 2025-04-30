open Location
open Bindlib
open Surf

type expr =
  | E_Const  of const * loc
  | E_Var    of expr var * loc
  | E_Bind   of expr  * (expr, expr) binder
  | E_Abs    of quant * (expr, expr) binder
  | E_App    of expr  * expr
  | E_Unary  of u_op  * expr
  | E_Binary of b_op  * expr * expr
  | E_Hole   of loc

let const : const -> loc -> expr box =
  fun c l -> box (E_Const(c, l))

let hole : loc -> expr box =
  fun l -> box (E_Hole(l))

let mk_fvar : loc -> expr var -> expr =
  fun l x -> E_Var(x, l)

let var : expr var -> expr box =
  box_var

let bind_raw : expr box -> (expr, expr) binder box -> expr box =
  box_apply2 (fun e b -> E_Bind(e, b))

let bind : expr box -> expr var -> expr box -> expr box =
  fun e x t -> bind_raw e (bind_var x t)

let abs_raw : quant -> (expr, expr) binder box -> expr box =
  fun q -> box_apply (fun b -> E_Abs(q, b))

let abs : quant -> expr var -> expr box -> expr box =
  fun q x t -> abs_raw q (bind_var x t)

let app : expr box -> expr box -> expr box =
  box_apply2 (fun t u -> E_App(t, u))

let unary : u_op -> expr box -> expr box =
  fun o -> box_apply (fun t -> E_Unary(o, t))

let binary : b_op -> expr box -> expr box -> expr box =
  fun o -> box_apply2 (fun t u -> E_Binary(o, t, u))

let rec box_expr : expr -> expr box =
  function
  | E_Const(c, l) -> const c l
  | E_Var(x, _)   -> var x
  | E_Bind(e, b)  -> bind_raw (box_expr e) (box_binder box_expr b)
  | E_Abs(q, b)   -> abs_raw q (box_binder box_expr b)
  | E_App(t, u)   -> app (box_expr t) (box_expr u)
  | E_Unary(o, e) -> unary o (box_expr e)
  | E_Binary(o, t, u) -> binary o (box_expr t) (box_expr u)
  | E_Hole(l) -> hole l

let show_expr : expr -> string =
  let rec show (ctx : ctxt) : expr -> string =
    function
    | E_Const(c, _) -> show_const c
    | E_Var(x, _)   -> name_of x
    | E_Bind(e, b)  -> let (x, t, ctx') = unbind_in ctx b in
                       "let " ^ name_of x ^ " = " ^ show ctx e ^ ".\n" ^ show ctx' t
    | E_Abs(q, b)   -> let (x, t, ctx') = unbind_in ctx b in
                       show_quant q ^ " " ^ name_of x ^ ". " ^ show ctx' t
    | E_App(t, u)   -> "(" ^ show ctx t ^ ") " ^ show ctx u
    | E_Unary(o, e) -> (show_u_op o) ^ " " ^ show ctx e
    | E_Binary(o, t, u) -> (show ctx t) ^ " " ^ (show_b_op o) ^ " " ^ (show ctx u)
    | E_Hole(_)         -> "_"
  in fun e -> show (free_vars (box_expr e)) e


module Var = struct
  type t = expr var
  let compare = compare_vars
end

module VarMap = Map.Make(Var)
module VarSet = Set.Make(Var)

type 'a var_map = 'a VarMap.t
type var_set = VarSet.t
