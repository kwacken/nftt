open Bindlib

module Binds = Map.Make(String)

type 'a error =
  | UnboundVariable of 'a * string
[@@derive show]

let show_error : ('a -> string) -> 'a error -> string =
  fun f (UnboundVariable(a, s)) -> "unbound " ^ s ^ "@" ^ f a

module type Type = sig
  type t
end

module Translate (A : Type) = struct
   type meta = A.t

   module E = Monad.ErrorT(struct type t = meta error end)(Monad.IdM)
   module M = Monad.ReadT(struct type t = meta Surf2.expr var Binds.t end)(E)

   let expr2_of_expr1_box : meta Surf1.expr -> (meta Surf2.expr box, meta error) result =
     let open M in let open Monad.MakeSyntax(M) in

     let rec inner : meta Surf1.expr -> meta Surf2.expr box M.t =
       function
       | Surf1.E_Const(a, c)  -> return (Surf2.const c a)
       | Surf1.E_Var(a, x)    ->
         let* ctx = ask in
         (match Binds.find_opt x ctx with
          | None    -> lift (E.fail @@ UnboundVariable(a, x))
          | Some(x) -> return (Surf2.var x))
       | Surf1.E_Bind(a, (l, x), e1, e2) ->
         let   v = new_var (fun x -> Surf2.mk_fvar x l) x in
         let* e1 = inner e1 in
         let* e2 = local (Binds.add x v) (inner e2) in
         return (Surf2.bind e1 v e2 a)
       | Surf1.E_Abs(a, q, (l, x), e) ->
         let  v = new_var (fun x -> Surf2.mk_fvar x l) x in
         let* e = local (Binds.add x v) (inner e) in
         return (Surf2.abs q v e a)
       | Surf1.E_App(a, t, u) ->
         let* t = inner t in let* u = inner u in
         return (Surf2.app t u a)
       | Surf1.E_Unary (a, o, t) ->
         let* t = inner t in
         return (Surf2.unary o t a)
       | Surf1.E_Binary(a, o, t, u) ->
         let* t = inner t in let* u = inner u in
         return (Surf2.binary o t u a)
       | Surf1.E_Hole l -> return (Surf2.hole l)
     in fun t -> M.run (inner t) (Binds.empty)

   let expr2_of_expr1 : meta Surf1.expr -> (meta Surf2.expr, meta error) result =
     fun e -> Result.map unbox (expr2_of_expr1_box e)

   let surf2_of_surf1 : meta Surf1.prog -> (meta Surf2.expr, meta error) result =
     expr2_of_expr1
end
