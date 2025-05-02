open Bindlib
open Surf

type 'a expr =
  | E_Const  of 'a * const
  | E_Var    of 'a * 'a expr var
  | E_Bind   of 'a * 'a expr  * ('a expr, 'a expr) binder
  | E_Abs    of 'a * quant * ('a expr, 'a expr) binder
  | E_App    of 'a * 'a expr  * 'a expr
  | E_Unary  of 'a * u_op  * 'a expr
  | E_Binary of 'a * b_op  * 'a expr * 'a expr
  | E_Hole   of 'a

let const : const -> 'a -> 'a expr box =
  fun c l -> box (E_Const(l, c))

let hole : 'a -> 'a expr box =
  fun l -> box (E_Hole(l))

let mk_fvar : 'a expr var -> 'a -> 'a expr =
  fun x l -> E_Var(l, x)

let var : 'a expr var -> 'a expr box =
  box_var

let bind_raw : 'a expr box -> ('a expr, 'a expr) binder box -> 'a -> 'a expr box =
  fun e b a -> box_apply2 (fun e b -> E_Bind(a, e, b)) e b

let bind : 'a expr box -> 'a expr var -> 'a expr box -> 'a -> 'a expr box =
  fun e x t -> bind_raw e (bind_var x t)

let abs_raw : quant -> ('a expr, 'a expr) binder box -> 'a -> 'a expr box =
  fun q b a -> box_apply (fun b -> E_Abs(a, q, b)) b

let abs : quant -> 'a expr var -> 'a expr box -> 'a -> 'a expr box =
  fun q x t -> abs_raw q (bind_var x t)

let app : 'a expr box -> 'a expr box -> 'a -> 'a expr box =
  fun t u a -> box_apply2 (fun t u -> E_App(a, t, u)) t u

let unary : u_op -> 'a expr box -> 'a -> 'a expr box =
  fun o t a -> box_apply (fun t -> E_Unary(a, o, t)) t

let binary : b_op -> 'a expr box -> 'a expr box -> 'a -> 'a expr box =
  fun o t u a -> box_apply2 (fun t u -> E_Binary(a, o, t, u)) t u

let rec box_expr : 'a expr -> 'a expr box =
  function
  | E_Const(l, c) -> const c l
  | E_Var(_, x)   -> var x
  | E_Bind(a, e, b)  -> bind_raw (box_expr e) (box_binder box_expr b) a
  | E_Abs(a, q, b)   -> abs_raw q (box_binder box_expr b) a
  | E_App(a, t, u)   -> app (box_expr t) (box_expr u) a
  | E_Unary(a, o, e) -> unary o (box_expr e) a
  | E_Binary(a, o, t, u) -> binary o (box_expr t) (box_expr u) a
  | E_Hole(l) -> hole l

let show_expr : 'a expr -> string =
  let rec show (ctx : ctxt) : 'a expr -> string =
    function
    | E_Const(_, c) -> show_const c
    | E_Var(_, x)   -> name_of x
    | E_Bind(_, e, b)  -> let (x, t, ctx') = unbind_in ctx b in
                       "let " ^ name_of x ^ " = " ^ show ctx e ^ ".\n" ^ show ctx' t
    | E_Abs(_, q, b)   -> let (x, t, ctx') = unbind_in ctx b in
                       show_quant q ^ " " ^ name_of x ^ ". " ^ show ctx' t
    | E_App(_, t, u)   -> "(" ^ show ctx t ^ ") " ^ show ctx u
    | E_Unary(_, o, e) -> (show_u_op o) ^ " " ^ show ctx e
    | E_Binary(_, o, t, u) -> (show ctx t) ^ " " ^ (show_b_op o) ^ " " ^ (show ctx u)
    | E_Hole(_)         -> "_"
  in fun e -> show (free_vars (box_expr e)) e


(* module Var = struct *)
(*   type t = expr var *)
(*   let compare = compare_vars *)
(* end *)

(* module VarMap = Map.Make(Var) *)
(* module VarSet = Set.Make(Var) *)

(* type 'a var_map = 'a VarMap.t *)
(* type var_set = VarSet.t *)
