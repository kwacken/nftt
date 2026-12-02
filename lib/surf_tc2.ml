open Bindlib

module Tc (A : Common.Showable) = struct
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
      if Array.length vars = 0 then Ty.show_in ctx ty else
        "forall"
        ^ Array.fold_right (fun v acc -> " " ^ name_of v ^ acc) vars ""
        ^ ", " ^ Ty.show_in ctx ty

    (* Reserve the names of free type variables before naming bound ones *)
    let show : t -> string =
      fun sch -> show_in (free_vars (box sch)) sch

    let subst : Ty.t Ty.var_map -> t -> t =
      fun s (Scheme(sch)) ->
      if mbinder_rank sch = 0 then Scheme(sch)
      else let (vars, ty) = unmbind sch in
        unbox (scheme vars (Ty.box (Ty.subst s ty)))

    let simple : Ty.t -> t =
      fun t -> unbox (scheme (Array.of_list []) (Ty.box t))
  end

  (* Substitutions; 'compose s1 s2' applies s2, then s1 *)
  module Subst : Monad.Monoid with type t = Ty.t Ty.var_map = struct
    type t = Ty.t Ty.var_map

    let default = Ty.VarMap.empty
    let compose = fun s1 s2 ->
      Ty.VarMap.union (fun _ l _ -> Some l) (Ty.VarMap.map (Ty.subst s1) s2) s1
  end

  type ssubst = Subst.t

  module TEnv = Map.Make(
    struct
      type t = expr var
      let compare = compare_vars
    end)

  type tenv = Scheme.t TEnv.t

  let fv_env : tenv -> Ty.var_set =
    fun env -> TEnv.fold
        (fun _ sch acc -> Ty.VarSet.union (Scheme.fv sch) acc)
        env
        Ty.VarSet.empty

  let subst_env : ssubst -> tenv -> tenv =
    fun s -> TEnv.map (Scheme.subst s)

  (* In binding order (compare_vars sorts newest first), which for
     top-level definitions is file order *)
  let show_env : tenv -> string =
    fun env -> TEnv.fold
        (fun x sch acc -> "  " ^ name_of x ^ " : " ^ Scheme.show sch ^ "\n" ^ acc)
        env ""

  type sort = Obj | Prop

  type error =
    | Unbound of meta * expr var
    | Unif    of meta * Ty.t * Ty.t
    | Occurs  of meta * Ty.t var * Ty.t
    | Sort    of meta * sort

  let show_sort : sort -> string =
    function
    | Obj  -> "an object"
    | Prop -> "a proposition"

  let show_error : error -> string =
    function
    | Unbound(a, x)   -> A.show a ^ ": unbound variable " ^ name_of x
    | Unif(a, t, u)   -> A.show a ^ ": cannot unify " ^ Ty.show t ^ " ~ " ^ Ty.show u
    | Occurs(a, x, t) -> A.show a ^ ": occurs check: " ^ name_of x ^ " in " ^ Ty.show t
    | Sort(a, s)      -> A.show a ^ ": expected " ^ show_sort s

  module TcLogM = Monad.WriteT(struct type t = string let default = "" let compose = (^) end)(Monad.IdM)
  module TcErrM = Monad.ErrorT(struct type t = error end)(TcLogM)
  module TcM    = Monad.StateT(struct type t = tenv * ctxt end)(TcErrM)

  open TcM
  open Monad.MakeSyntax(TcM)

  type 'a tc = 'a TcM.t

  let throw : error -> 'a tc =
    fun e -> lift (TcErrM.fail e)

  let tell : string -> unit tc =
    fun s -> lift (TcErrM.lift (TcLogM.tell s))

  (* Run m under a modified environment, then restore it *)
  let with_env : (tenv -> tenv) -> 'a tc -> 'a tc =
    fun f m ->
    let* (env, ctx) = get in
    let* ()         = set (f env, ctx) in
    let* a          = m in
    let* (_, ctx)   = get in
    let* ()         = set (env, ctx) in
    return a

  let unbind_tc : (expr, expr) binder -> (expr var * expr) tc =
    fun b ->
    let* (env, ctx)   = get in
    let  (x, e, ctx)  = unbind_in ctx b in
    let* ()           = set (env, ctx) in
    return (x, e)

  let lookup : meta -> expr var -> Scheme.t tc =
    fun a x ->
    let* (env, _) = get in
    match TEnv.find_opt x env with
    | Some(sch) -> return sch
    | None      -> throw (Unbound(a, x))

  let report_hole : meta -> unit tc =
    fun a ->
    let* (env, _) = get in
    tell ("hole at " ^ A.show a ^ ":\n" ^ show_env env)

  let instantiate : Scheme.t -> Ty.t tc =
    fun (Scheme(sch)) ->
    let* (env, ctx)   = get in
    let  (_, ty, ctx) = unmbind_in ctx sch in
    let* ()           = set (env, ctx) in
    return ty

  let generalize : Ty.t -> Scheme.t tc =
    fun t ->
    let* (env, _) = get in
    let z = Ty.VarSet.elements (Ty.VarSet.diff (Ty.fv t) (fv_env env)) in
    return (unbox (Scheme.scheme (Array.of_list z) (Ty.box t)))

  let occurs : meta -> Ty.t var -> Ty.t -> ssubst tc =
    fun a x t ->
    match t with
    | Ty.T_Var y when compare_vars x y = 0  -> return Subst.default
    | _          when Ty.VarSet.mem x (Ty.fv t) -> throw (Occurs(a, x, t))
    | _                                     -> return (Ty.VarMap.singleton x t)

  let unify : meta -> Ty.t -> Ty.t -> ssubst tc =
    fun a ->
    let rec unify (t : Ty.t) (u : Ty.t) =
      match t, u with
      | T_Lit i, T_Lit j when i = j -> return Subst.default
      | T_Var x, t | t, T_Var x     -> occurs a x t
      | T_Fun(t, u), T_Fun(p, q)    ->
        let* tp = unify t p in
        let* uq = unify (Ty.subst tp u) (Ty.subst tp q) in
        return (Subst.compose uq tp)
      | T_Adj(i, t), T_Adj(j, u)    ->
        if i < j then
          unify t (Ty.reduc (T_Adj(j - i, u)))
        else
          unify (Ty.reduc (T_Adj(i - j, t))) u
      | T_Adj(i, t), T_Lit(j)
      | T_Lit(j),    T_Adj(i, t)    -> unify t (T_Lit(j - i))
      | _, _ -> throw (Unif(a, t, u))
    in fun t u -> unify (Ty.reduc t) (Ty.reduc u)

  let rec infer : expr -> (ssubst * Ty.t) tc =
    function
    | E_Const(_, Surf.C_EmptySet) ->
      return (Subst.default, Ty.fresh_var "0")
    | E_Var(a, x) ->
      let* sch = lookup a x in
      let* ty  = instantiate sch in
      return (Subst.default, ty)
    | E_Bind(_, t, b) ->
      let* (s1, t_ty) = infer t in
      let* (x, body)  = unbind_tc b in
      let* gen_t_ty   = with_env (subst_env s1) (generalize t_ty) in
      let* (s2, b_ty) = with_env
          (fun env -> subst_env s1 (TEnv.add x gen_t_ty env))
          (infer body) in
      return (Subst.compose s2 s1, b_ty)
    | E_Abs(_, Surf.Q_Fun, b) ->
      let* (x, body)  = unbind_tc b in
      let  fresh      = Ty.fresh_var (name_of x) in
      let* (s1, b_ty) = with_env (TEnv.add x (Scheme.simple fresh)) (infer body) in
      return (s1, Ty.T_Fun(Ty.subst s1 fresh, b_ty))
    | E_Abs(_, Surf.Q_Compr, b) ->
      let* (x, body) = unbind_tc b in
      let  fresh     = Ty.fresh_var (name_of x) in
      let* s1        = with_env (TEnv.add x (Scheme.simple fresh)) (infer_p body) in
      return (s1, Ty.subst s1 (Ty.T_Adj(1, fresh)))
    | E_App(a, t, u) ->
      let  fresh      = Ty.fresh_var "a" in
      let* (s1, t_ty) = infer t in
      let* (s2, u_ty) = with_env (subst_env s1) (infer u) in
      let* s3         = unify a (Ty.subst s2 t_ty) (Ty.T_Fun(u_ty, fresh)) in
      return (Subst.compose s3 (Subst.compose s2 s1), Ty.subst s3 fresh)
    | E_Hole(a) ->
      let* () = report_hole a in
      return (Subst.default, Ty.fresh_var "_")
    | E_Abs(a, (Surf.Q_Forall | Surf.Q_Exist), _)
    | E_Binary(a, _, _, _)
    | E_Unary(a, _, _) -> throw (Sort(a, Obj))

  and infer_p : expr -> ssubst tc =
    function
    | E_Abs(_, (Surf.Q_Forall | Surf.Q_Exist), b) ->
      let* (x, body) = unbind_tc b in
      let  fresh     = Ty.fresh_var (name_of x) in
      with_env (TEnv.add x (Scheme.simple fresh)) (infer_p body)
    | E_Binary(a, Surf.B_Eq, p, q) ->
      let* (s1, p_ty) = infer p in
      let* (s2, q_ty) = with_env (subst_env s1) (infer q) in
      let* s3         = unify a (Ty.subst s2 p_ty) q_ty in
      return (Subst.compose s3 (Subst.compose s2 s1))
    | E_Binary(a, Surf.B_In, p, q) ->
      let* (s1, p_ty) = infer p in
      let* (s2, q_ty) = with_env (subst_env s1) (infer q) in
      let* s3         = unify a (Ty.subst s2 (Ty.T_Adj(1, p_ty))) q_ty in
      return (Subst.compose s3 (Subst.compose s2 s1))
    | E_Binary(_, (Surf.B_And | Surf.B_Or | Surf.B_Impl), p, q) ->
      let* s1 = infer_p p in
      let* s2 = with_env (subst_env s1) (infer_p q) in
      return (Subst.compose s2 s1)
    | E_Unary(_, Surf.U_Neg, p) -> infer_p p
    | E_Hole(a) ->
      let* () = report_hole a in
      return Subst.default
    | E_Const(a, _)
    | E_Var(a, _)
    | E_Bind(a, _, _)
    | E_Abs(a, (Surf.Q_Fun | Surf.Q_Compr), _)
    | E_App(a, _, _) -> throw (Sort(a, Prop))

  let infer_ty : expr -> Ty.t tc =
    fun e ->
    let* (s, ty) = infer e in
    return (Ty.subst s ty)

  (* The principal scheme of e, with the log of hole reports *)
  let check_ty : expr -> (Scheme.t, error) result * string =
    fun e -> run (bind (infer_ty e) generalize) (TEnv.empty, empty_ctxt)
end
