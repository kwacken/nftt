open Bindlib

let expr2_of_expr1_box: Surf1.expr -> Surf2.expr box =
  let open Surf2 in
  let rec inner (ctx : (string * expr var) list) =
    function
    | Surf1.E_Const(c, l)  -> const c l
    | Surf1.E_Var(x, _)    ->
      (match List.assoc_opt x ctx with
       | None -> failwith (x ^ " is unbound")
       | Some(x) -> var x)
    | Surf1.E_Bind((x, l), e, b) ->
      let v = new_var (mk_fvar l) x in
      bind (inner ctx e) v (inner ((x, v) :: ctx) b)
    | Surf1.E_Abs(q, (x, l), b) ->
      let v = new_var (mk_fvar l) x in
      abs q v (inner ((x, v) :: ctx) b)
    | Surf1.E_App(t, u) ->
      app (inner ctx t) (inner ctx u)
    | Surf1.E_Unary (o, t) ->
      unary o (inner ctx t)
    | Surf1.E_Binary(o, t, u) ->
      binary o (inner ctx t) (inner ctx u)
    | Surf1.E_Hole l -> hole l
  in inner []

let expr2_of_expr1 : Surf1.expr -> Surf2.expr =
  fun e -> unbox (expr2_of_expr1_box e)

let surf2_of_surf1 : Surf1.prog -> Surf2.expr =
  expr2_of_expr1
