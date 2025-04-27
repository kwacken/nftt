open Surf
open Surf2
open Bindlib

module FV = Set.Make(String)
type fv_set = FV.t

module Subst = Map.Make(String)
type 'a subst = 'a Subst.t


module type Contextual = sig
  type t
  val fv    : t -> fv_set
  val subst : t subst -> t -> t
end

module Ty = struct
  type t =
  | T_Lit of int
  | T_Var of string
  | T_Adj of int * t
  | T_Fun of t * t

  let rec show : t -> string =
    function
    | T_Lit(i)    -> string_of_int i
    | T_Var(x)    -> x
    | T_Adj(i, t) -> show t ^ "+" ^ string_of_int i
    | T_Fun(t, u) -> show t ^ " -> " ^ show u

  (* Normalize and change the relative type by 'adj' *)
  let rec adjust (adj : int) (t : t): t =
    match t with
    | T_Lit x -> T_Lit (x + adj)
    | T_Var _ -> if adj <> 0 then T_Adj(adj, t) else t
    | T_Adj (i, t) -> adjust (adj + i) t
    | T_Fun (t, u) -> T_Fun(adjust adj t, adjust adj u)

  (* Normalize *)
  let reduc : t -> t = adjust 0

  let fv : t -> fv_set =
    let rec fv (t : t) =
      match t with
      | T_Lit _ -> FV.empty
      | T_Var x -> FV.singleton x
      | T_Adj (_, t) -> fv t
      | T_Fun (t, u) -> FV.union (fv t) (fv u)
    in fv

  let subst : t subst -> t -> t =
    let rec subst (s : t subst) (t : t) =
      match t with
      | T_Lit _ -> t
      | T_Var x -> Option.value (Subst.find_opt x s) ~default:t
      | T_Adj (i, t) -> T_Adj (i, subst s t)
      | T_Fun (t, u) -> T_Fun (subst s t, subst s u)
   in fun s x -> reduc (subst s x)
end

let compose_ty_subst : Ty.t subst -> Ty.t subst -> Ty.t subst =
  fun s1 s2 -> Subst.union (fun _ l _ -> Some l) (Subst.map (Ty.subst s1) s2) s1

module Scheme = struct
  type t = Scheme of string list * Ty.t

  let fv    : t -> fv_set =
    fun (Scheme(ls, t)) -> FV.diff (Ty.fv t) (FV.of_list ls)

  let subst : Ty.t subst -> t -> t =
    fun s (Scheme(ls, t)) -> Scheme(ls, Ty.subst (Subst.filter (fun k _ -> not (List.mem k ls)) s) t)

  let simple : Ty.t -> t =
    fun t -> Scheme([], t)

  let show : t -> string =
    fun (Scheme(ls, t)) -> List.fold_right (fun s acc -> acc ^ " " ^ s) ls "forall"
                         ^ ", " ^ Ty.show t
end

module Env = struct
  type t = Scheme.t subst

  let empty : t = Subst.empty

  let fv    : t -> fv_set =
    fun env -> Subst.fold (fun _ scheme acc -> FV.union (Scheme.fv scheme) acc) env FV.empty

  let subst : Ty.t subst -> t -> t =
    fun s -> Subst.map (Scheme.subst s)

  let remove : string -> t -> t =
    Subst.remove

  let show : t -> string =
    fun t -> Subst.fold (fun k sch acc -> k ^ " : " ^ Scheme.show sch ^ "\n" ^ acc) t ""
end

module InferState = struct
  type 'a t = Env.t -> int -> (int * 'a, string (* TODO *)) result

  let run : 'a t -> ('a, string) result =
    fun m ->
    match m (Env.empty) 0 with
    | Ok(_, a) -> Ok(a)
    | Error(s) -> Error(s)

  let return : 'a -> 'a t =
    fun a _ i -> Ok(i, a)

  let fail : string -> 'a t =
    fun s _ _ -> Error(s)

  let ask : Env.t t =
    fun e i -> Ok(i, e)

  let lookup : string -> Scheme.t t =
    fun s e i ->
    match Subst.find_opt s e with
    | None    -> Error("unbound variable: " ^ s)
    | Some(s) -> Ok(i, s)

  let local : (Env.t -> Env.t) -> (unit -> 'a t) -> 'a t =
    fun f m -> fun e -> m () (f e)

  let ( let@ ) = local

  let bind : 'a t -> ('a -> 'b t) -> 'b t =
    fun m f -> fun e i -> Result.bind (m e i) (fun (i, a) -> f a e i)

  let ( let* ) = bind

  let fresh_var : string -> Ty.t t =
    fun s _ i -> Ok(i + 1, T_Var(s ^ ":" ^ string_of_int i))

  let instantiate : Scheme.t -> Ty.t t =
    fun (Scheme(ls, t)) ->
    let* assignment = List.fold_right (fun str acc -> let* fresh = fresh_var "$" in let* acc = acc in return ((str, fresh) :: acc)) ls (return []) in
    let  subst      = List.fold_right (fun (k, t) acc -> Subst.add k t acc) assignment (Subst.empty) in
    return (Ty.subst subst t)

  let generalize : Ty.t -> Scheme.t t =
    fun t ->
      let* env = ask in
      return (Scheme.Scheme(FV.elements (FV.diff (Ty.fv t) (Env.fv env)), t))

end

module ISt = InferState

let occurs : string -> Ty.t -> (Ty.t subst) ISt.t =
  fun x t ->
  if Ty.T_Var x = t then
    ISt.return (Subst.empty)
  else if FV.mem x (Ty.fv t) then
    ISt.fail ("occurs fail: " ^ x ^ " ~ " ^ Ty.show t)
  else
    ISt.return (Subst.singleton x t)


let unify : Ty.t -> Ty.t -> (Ty.t subst) ISt.t =
  let open ISt in
  let rec unify (t : Ty.t) (u : Ty.t) =
    match t, u with
    | T_Lit i, T_Lit j when i = j -> return Subst.empty
    | T_Var x, t | t, T_Var x     -> occurs x t
    | T_Fun(t, u), T_Fun(p, q)    ->
      let* tp = unify t p in
      let* uq = unify (Ty.subst tp u) (Ty.subst tp q) in
      return (compose_ty_subst tp uq)
    | T_Adj(i, t), T_Adj(j, u)    ->
      if i < j then
        unify t (Ty.reduc (T_Adj(j - i, u)))
      else
        unify (Ty.reduc (T_Adj(i - j, t))) u
    | T_Adj(i, t), T_Lit(j)
    | T_Lit(j),    T_Adj(i, t)    -> unify t (T_Lit(j - i))
    | _, _ -> fail ("cannot unify: " ^ Ty.show t ^ " ~ " ^ Ty.show u)
  in fun t u -> unify (Ty.reduc t) (Ty.reduc u)

let infer : ctxt -> expr -> (Ty.t subst * Ty.t) ISt.t =
  let open ISt in

  let rec infer (g : ctxt) (e : expr) =
    match e with
    | E_Const(C_EmptySet, _) ->
      let* fresh = fresh_var "0" in
      return (Subst.empty, fresh)
    | E_Var(x, _)       ->
      let* sigma = lookup (name_of x) in
      let* ty    = instantiate sigma  in
      return (Subst.empty, ty)
    | E_Bind(t, b)      ->
      let* (s1, t_ty)   = infer g t       in
      let  (x, body, g) = unbind_in g b   in
      let* gen_t_ty     =
        let@ _ = Env.subst s1 in
        generalize t_ty
      in
      let@ _            = Subst.add (name_of x) gen_t_ty in
      let@ _            = Env.subst s1                   in
      let* (s2, b_ty)   = infer g body    in
      return (compose_ty_subst s1 s2, b_ty)
    | E_Abs(B_Fun, b)   ->
      let  (x, body, g) = unbind_in g b         in
      let* fresh        = fresh_var (name_of x) in
      let@ _            = Subst.add (name_of x) (Scheme.simple fresh) in
      let* (s1, b_ty)   = infer g body in
      return (s1, Ty.T_Fun(Ty.subst s1 fresh, b_ty))
    | E_Abs(B_Compr, b)   ->
      let  (x, body, g) = unbind_in g b         in
      let* fresh        = fresh_var (name_of x) in
      let@ _            = Subst.add (name_of x) (Scheme.simple fresh) in
      let* s1           = infer_p g body in
      return (s1, Ty.subst s1 (Ty.T_Adj(1, fresh)))
    | E_App(t, u)       ->
      let* fresh      = fresh_var "a" in
      let* (s1, t_ty) = infer g t     in
      let@ _          = Env.subst s1  in
      let* (s2, u_ty) = infer g u     in
      let* s3         = unify (Ty.subst s2 t_ty) (Ty.T_Fun(u_ty, fresh)) in
      return (compose_ty_subst s3 (compose_ty_subst s2 s1), Ty.subst s3 fresh)
    | E_Hole(_)         ->
      let* env = ask in print_endline (Env.show env);
      let* fresh = fresh_var "_" in
      return (Subst.empty, fresh)
    | E_Abs(B_Forall, _) | E_Abs(B_Exist, _)
    | E_Binary(_, _, _) | E_Unary(_, _) -> fail "got prop, expected obj"

  and infer_p (g : ctxt) (e : expr) =
    match e with
    | E_Abs(B_Forall, b) | E_Abs(B_Exist, b) ->
      let (x, body, g) = unbind_in g b in
      let* fresh       = fresh_var (name_of x) in
      let@ _           = Subst.add (name_of x) (Scheme.simple fresh) in
      infer_p g body
    | E_Binary(B_Eq, p, q) ->
      let* (s1, p_ty) = infer g p    in
      let@ _          = Env.subst s1 in
      let* (s2, q_ty) = infer g q    in
      let* s3         = unify (Ty.subst s2 p_ty) q_ty in
      return (compose_ty_subst s3 (compose_ty_subst s2 s1))
    | E_Binary(B_In, p, q) ->
      let* (s1, p_ty) = infer g p    in
      let@ _          = Env.subst s1 in
      let* (s2, q_ty) = infer g q    in
      let* s3         = unify (Ty.subst s2 (Ty.T_Adj(1, p_ty))) q_ty in
      return (compose_ty_subst s3 (compose_ty_subst s2 s1))
    | E_Binary(B_And, p, q) | E_Binary(B_Or, p, q) ->
      let* s1 = infer_p g p  in
      let@ _  = Env.subst s1 in
      let* s2 = infer_p g q  in
      return (compose_ty_subst s2 s1)
    | E_Binary(B_Impl, p, q) ->
      let* s1 = infer_p g p  in
      let@ _  = Env.subst s1 in
      let* s2 = infer_p g q  in
      return (compose_ty_subst s2 s1)
    | E_Unary(U_Neg, p) -> infer_p g p
    | E_Hole(_)         ->
      let* env = ask in print_endline (Env.show env);
      return Subst.empty
    | _ -> fail "got obj, expected prop"

  in infer

let infer_ty : expr -> Ty.t ISt.t =
  fun e ->
  let open ISt in
  let* (s, ty) = infer empty_ctxt e in
  return (Ty.subst s ty)

let check_ty : expr -> (Scheme.t, string) result =
  fun e -> ISt.run (ISt.bind (infer_ty e) ISt.generalize)

