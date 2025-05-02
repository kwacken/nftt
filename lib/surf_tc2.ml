open Bindlib

module type Type = sig
  type t
end

module Tc (A : Type) = struct
  type meta = A.t
  type expr = meta Surf2.expr

  let mvar_mem =
    fun v bnd ->
    Option.is_some (Array.find_opt (fun v' ->
        if compare_vars v v' = 0 then true else false) bnd)

  module Ty = struct
    type t =
      | T_Lit of int
      | T_Var of t var
      | T_Adj of int * t
      | T_Fun of t * t

    type ty = t

    module Var = struct
      type t = ty var
      let compare = compare_vars
    end

    module VarMap = Map.Make(Var)
    module VarSet = Set.Make(Var)

    type 'a var_map = 'a VarMap.t
    type var_set = VarSet.t

    (* Normalize and change the relative type by 'adj' *)
    let rec adjust (adj : int) (t : t): t =
      match t with
      | T_Lit x -> T_Lit (x + adj)
      | T_Var _ -> if adj <> 0 then T_Adj(adj, t) else t
      | T_Adj (i, t) -> adjust (adj + i) t
      | T_Fun (t, u) -> T_Fun(adjust adj t, adjust adj u)

    (* Normalize *)
    let reduc : t -> t = adjust 0

    let rec fv_in : t mvar -> t -> var_set =
      fun bnd -> function
        | T_Lit(_) -> VarSet.empty
        | T_Var(v) -> if mvar_mem v bnd then
            VarSet.empty else
            VarSet.singleton v
        | T_Adj(_, t) -> fv_in bnd t
        | T_Fun(t, u) -> VarSet.union (fv_in bnd t) (fv_in bnd u)

    let fv : t -> var_set =
      fv_in (Array.of_list [])

    let lit : int -> t box =
      fun i -> box (T_Lit(i))

    let mk_fvar : t var -> t =
      fun t -> T_Var(t)

    let var : t var -> t box =
      box_var

    let adj : int -> t box -> t box =
      fun i -> box_apply (fun t -> T_Adj(i, t))

    let func : t box -> t box -> t box =
      box_apply2 (fun t u -> T_Fun(t, u))

    let rec box : t -> t box =
      function
      | T_Lit(i) -> lit i
      | T_Var(x) -> var x
      | T_Adj(i, t) -> adj i (box t)
      | T_Fun(t, u) -> func (box t) (box u)

    let rec show_in (ctx : ctxt) : t -> string =
      function
      | T_Lit(i) -> string_of_int i
      | T_Var(x) -> name_of x
      | T_Adj(i, t) -> "(" ^ show_in ctx t ^ " +" ^ string_of_int i ^ ")"
      | T_Fun(t, u) -> "(" ^ show_in ctx t ^ " → " ^ show_in ctx u ^ ")"

    let show : t -> string =
      show_in empty_ctxt

    let subst : t var_map -> t -> t =
      fun s ty ->
      let (vars, vals) = List.split (VarMap.bindings s) in
      let (var_arr, val_arr) = (Array.of_list vars, Array.of_list vals) in
      reduc (msubst (unbox (bind_mvar var_arr (box ty))) val_arr)

    let fresh_var : string -> t =
      fun s -> mk_fvar (new_var mk_fvar s)
  end

  module Scheme = struct
    type t = Scheme of (Ty.t, Ty.t) mbinder

    let fv : t -> Ty.var_set =
      fun (Scheme(b)) ->
      if mbinder_rank b = 0 then
        Ty.VarSet.empty
      else
        let (bnd, t) = (unmbind b) in
        Ty.fv_in bnd t

    let scheme_raw : (Ty.t, Ty.t) mbinder box -> t box =
      box_apply (fun b -> Scheme(b))

    let scheme : Ty.t mvar -> Ty.t box -> t box =
      fun x t -> scheme_raw (bind_mvar x t)

    let box : t -> t box =
      fun (Scheme(sch)) -> scheme_raw (box_mbinder Ty.box sch)

    let show_in (ctx : ctxt) : t -> string =
      fun (Scheme(sch)) ->
      let (vars, ty, ctx) = unmbind_in ctx sch in
      "forall" ^ Array.fold_left (fun acc v -> " " ^ name_of v ^ acc) (", " ^ Ty.show_in ctx ty) vars

    let show : t -> string = show_in empty_ctxt

    let subst : Ty.t Ty.var_map -> t -> t =
      fun s (Scheme(sch)) ->
      if mbinder_rank sch = 0 then Scheme(sch)
      else let (vars, ty) = unmbind sch in
        unbox (scheme vars (Ty.box (Ty.subst s ty)))

    let simple : Ty.t -> t =
      fun t -> unbox (scheme (Array.of_list []) (Ty.box t))
  end

  module TEnv = Map.Make(
    struct
      type t = expr var
      let compare = compare_vars
    end)

  type tenv = Scheme.t TEnv.t

(* module Env = struct *)
(*   type t = Scheme.t var_map * ctxt *)

(*   let empty = VarMap.empty, empty_ctxt *)

(*   let lookup : expr var -> t -> Scheme.t option = *)
(*     fun v (s, _) -> VarMap.find_opt v s *)

(*   let fv : t -> Ty.var_set = *)
(*      fun env -> VarMap.fold *)
(*          (fun _ scheme acc -> Ty.VarSet.union (Scheme.fv scheme) acc) *)
(*          (fst env) *)
(*          Ty.VarSet.empty *)

(*   let show : t -> string = *)
(*      fun env -> VarMap.fold *)
(*          (fun x scheme acc -> name_of x ^ " : " ^ (Scheme.show_in (snd env) scheme) ^ "\n" ^ acc) *)
(*          (fst env) "" *)

(*   let subst : Ty.t Ty.var_map -> t -> t = *)
(*     fun s (env, g) -> *)
(*     (VarMap.map (fun sch -> Scheme.subst s sch) env, g) *)
(* end *)

  type error =
    | Unif      of Ty.t * Ty.t
    | Occurs    of Ty.t var * Ty.t

  module TcLogM = Monad.WriteT(struct type t = string let default = "" let compose = (^) end)(Monad.IdM)
  module TcErrM = Monad.ErrorT(struct type t = error end)(TcLogM)
  module TcM    = Monad.StateT(struct type t = tenv * ctxt end)(TcErrM)
  module TVarS  = Ty.VarSet
  module TCtx   = Ty.VarMap

  open TcM
  open Monad.MakeSyntax(TcM)

  let fv : tenv -> Ty.var_set =
     fun env -> TEnv.fold
         (fun _ scheme acc -> TVarS.union (Scheme.fv scheme) acc)
         env
         TVarS.empty

  type 'a tc = 'a TcM.t

  let instantiate : Scheme.t -> Ty.t tc =
    fun (Scheme(scheme)) ->
    let* (env, ctx)   = get in
    let  (_, ty, ctx) = unmbind_in ctx scheme in
    let* _            = set (env, ctx) in
    return ty

  let generalize : Ty.t -> Scheme.t t =
    fun t ->
      let* (env, _) = get in
      let z = TVarS.elements (TVarS.diff (Ty.fv t) (fv env)) in
      return (unbox (Scheme.scheme (Array.of_list z) (Ty.box t)))


  module Subst : Monad.Monoid with type t = Ty.t Ty.var_map = struct
    type t = Ty.t Ty.var_map

    let default = TCtx.empty
    let compose = fun s1 s2 -> TCtx.union (fun _ l _ -> Some l) (TCtx.map (Ty.subst s1) s2) s1
  end

  type ssubst = Subst.t
  open Subst

  let occurs : Ty.t var -> Ty.t -> ssubst tc =
    fun x t ->
    match t with
    | Ty.T_Var y when compare_vars x y = 0  -> return default
    | _          when TVarS.mem x (Ty.fv t) ->
      let* (_, _) = get in
      lift @@ TcErrM.fail (Occurs(x, t)) (* ("occurs fail: " ^ name_of x ^ " ~ " ^ show_in env t) *)
    | _                                     -> return (TCtx.singleton x t)


let unify : Ty.t -> Ty.t -> ssubst tc =

  let rec unify (t : Ty.t) (u : Ty.t) =
    match t, u with
    | T_Lit i, T_Lit j when i = j -> return default
    | T_Var x, t | t, T_Var x     -> occurs x t
    | T_Fun(t, u), T_Fun(p, q)    ->
      let* tp = unify t p in
      let* uq = unify (Ty.subst tp u) (Ty.subst tp q) in
      return (compose tp uq)
    | T_Adj(i, t), T_Adj(j, u)    ->
      if i < j then
        unify t (Ty.reduc (T_Adj(j - i, u)))
      else
        unify (Ty.reduc (T_Adj(i - j, t))) u
    | T_Adj(i, t), T_Lit(j)
    | T_Lit(j),    T_Adj(i, t)    -> unify t (T_Lit(j - i))
    | _, _ -> lift @@ TcErrM.fail (Unif(t, u))
  in fun t u -> unify (Ty.reduc t) (Ty.reduc u)

let infer : expr -> (ssubst * Ty.t) tc =
  let open Ty in

  let rec infer : expr -> (ssubst * Ty.t) tc =
    function
    | E_Const(_, Surf.C_EmptySet) ->
      let fresh = fresh_var "0" in
      return (default, fresh)
    | E_Var(_, x)       ->
      let* sigma = lookup x in
      let* ty    = instantiate sigma  in
      return (default, ty)
    | E_Bind(_, t, b)      ->
      let* (s1, t_ty)   = infer t       in
      let  (x, body, g) = unbind_in g b   in
      let* gen_t_ty     = local (Env.subst s1) (generalize t_ty) in
      let* (s2, b_ty)   = local (
          fun (e, g) -> (Env.subst s1 (Surf2.VarMap.add x gen_t_ty e, g))
        ) (infer body)    in
      return (compose s1 s2, b_ty)
    | E_Abs(B_Fun, b)   ->
      let  (x, body, g) = unbind_in g b         in
      let  fresh        = fresh_var (name_of x) in
      let* (s1, b_ty)   = local (
          fun (e, g) -> Surf2.VarMap.add x (Scheme.simple fresh) e, g
        ) (infer body) in
      return (s1, Ty.T_Fun(Ty.subst s1 fresh, b_ty))
    | E_Abs(B_Compr, b)   ->
      let  (x, body, g) = unbind_in g b         in
      let  fresh        = fresh_var (name_of x) in
      let* s1           = local (
          fun (e, g) -> Surf2.VarMap.add x (Scheme.simple fresh) e, g
        ) (infer_p g body) in
      return (s1, Ty.subst s1 (Ty.T_Adj(1, fresh)))
    | E_App(t, u)       ->
      let  fresh      = fresh_var "a" in
      let* (s1, t_ty) = infer t     in
      let* (s2, u_ty) = local (Env.subst s1) (infer u) in
      let* s3         = unify (Ty.subst s2 t_ty) (Ty.T_Fun(u_ty, fresh)) in
      return (compose s3 (compose s2 s1), Ty.subst s3 fresh)
    | E_Hole(_)         ->
      let* env = get in print_endline (Env.show env);
      let fresh = fresh_var "_" in
      return (VarMap.empty, fresh)
    | E_Abs(B_Forall, _) | E_Abs(B_Exist, _)
    | E_Binary(_, _, _) | E_Unary(_, _) -> fail "got prop, expected obj"

  and infer_p : expr -> ssubst tc =
    function
    | E_Abs(B_Forall, b) | E_Abs(B_Exist, b) ->
      let (x, body, g) = unbind_in g b in
      let  fresh       = fresh_var (name_of x) in
      local (fun (e, g) -> Surf2.VarMap.add x (Scheme.simple fresh) e, g)
        (infer_p g body)
    | E_Binary(B_Eq, p, q) ->
      let* (s1, p_ty) = infer p    in
      let* (s2, q_ty) = local (Env.subst s1) (infer q) in
      let* s3         = unify (Ty.subst s2 p_ty) q_ty in
      return (compose s3 (compose s2 s1))
    | E_Binary(B_In, p, q) ->
      let* (s1, p_ty) = infer p    in
      let* (s2, q_ty) = local (Env.subst s1) (infer q)    in
      let* s3         = unify (Ty.subst s2 (Ty.T_Adj(1, p_ty))) q_ty in
      return (compose s3 (compose s2 s1))
    | E_Binary(B_And, p, q) | E_Binary(B_Or, p, q) | E_Binary(B_Impl, p, q) ->
      let* s1 = infer_p g p  in
      let* s2 = local (Env.subst s1) (infer_p g q) in
      return (compose s2 s1)
    | E_Unary(U_Neg, p) -> infer_p g p
    | E_Hole(_)         ->
      let* env = get in print_endline (Env.show env);
      return VarMap.empty
    | _ -> fail "got obj, expected prop"

  in infer

let infer_ty : expr -> Ty.t tc =
  fun e ->
  let* (s, ty) = infer e in
  return (Ty.subst s ty)

let check_ty : expr -> (Scheme.t, error) result =
  fun e -> run (bind (infer_ty e) generalize) (TEnv.empty, empty_ctxt)

end
