open Surf
open Surf2
open Bindlib


type ty =
  | T_Lit of int
  | T_Var of ty var
  | T_Adj of int * ty
  | T_Fun of ty * ty

let lit : int -> ty box =
  fun i -> box (T_Lit(i))

let mk_fvar : ty var -> ty =
  fun x -> T_Var(x)

let var : ty var -> ty box =
  box_var

let adj : int -> ty box -> ty box =
  fun i -> box_apply (fun b -> T_Adj(i, b))

let func : ty box -> ty box -> ty box =
  box_apply2 (fun a b -> T_Fun(a, b))

let rec box_ty : ty -> ty box =
  function
  | T_Lit l -> lit l
  | T_Var x -> var x
  | T_Adj(i, t) -> adj i (box_ty t)
  | T_Fun(t, u) -> func (box_ty t) (box_ty u)

let reduc_ty (t : ty): ty =
  let rec reduc_ty_ (t : ty) (adj : int): ty =
    match (t : ty) with
    | T_Lit _ | T_Var _ -> if adj <> 0 then T_Adj(adj, t) else t
    | T_Adj (i, t) -> reduc_ty_ t (adj + i)
    | T_Fun (t, u) -> T_Fun(reduc_ty_ t adj, reduc_ty_ u adj)
  in reduc_ty_ t 0

module Var = struct
  type t = ty var
  let compare = compare_vars
end
module FV = Set.Make(Var)

type fv_set = FV.t

let fv_ty : ty -> fv_set =
  let rec fv (acc : fv_set) (t : ty) =
    match t with
    | T_Lit _ -> acc
    | T_Var x -> FV.add x acc
    | T_Adj (_, t) -> fv acc t
    | T_Fun (t, u) -> fv (fv acc t) u
  in fv FV.empty

type cnstr = (ty * ty) list
type asgn  = (ty var * ty) list

let subst_free (v : ty var) (x : ty) (t : ty) =
  subst (unbox (bind_var v (box_ty t))) x

let solve_cnstr : cnstr -> asgn option =
  let rec solve (acc : asgn) (ls : cnstr): asgn option =
    match ls with
    | [] -> Some (List.rev acc)
    | hd :: tl -> (
        match hd with
        | (l, r) when l = r -> solve acc tl
        | (T_Var x, ty)      ->
          if FV.mem x (fv_ty ty) then None
          else List.map (fun (l, r) -> subst_free x ty l, subst_free x ty r) tl
            |> solve ((x, ty) :: acc)
        | (ty, T_Var x)      -> solve acc ((T_Var x, ty) :: tl)
        | (T_Adj (i, l), T_Adj (j, r)) -> solve acc ((T_Adj (i - j, l), r) :: tl)
        | (T_Adj (i, l), T_Lit j) -> solve acc ((l, T_Lit (j - i)) :: tl)
        | (l, T_Adj(i, r)) -> solve acc ((T_Adj(i, r), l) :: tl)
        | (T_Fun (t1, u1), T_Fun (t2, u2)) -> solve acc ((t1, t2) :: (u1, u2) :: tl)
        | _ -> None
    )
  in fun x -> solve [] (List.map (fun (l, r) -> reduc_ty l, reduc_ty r) x)

let subst_asgn : ty -> asgn -> ty =
  List.fold_left (fun t (x, r) -> subst_free x r t)

type scheme = (ty, ty) mbinder

let scheme_of_ty =
  fun ty -> unbox (bind_mvar (Array.of_list (FV.elements (fv_ty ty))) (box_ty ty))

let principle_ty : ty -> cnstr -> scheme option =
  fun ty cs -> solve_cnstr cs
            |> Option.map (fun x -> scheme_of_ty (subst_asgn ty x))

module EVar = struct
  type t = expr var
  let compare = compare_vars
end
module Ctx = Map.Make(EVar)

type ctx = scheme Ctx.t

let ( let* ) = Option.bind

let rec infer (ctx : ctx) (e : expr): (ty * cnstr) option =
  match e with
  | E_Const(C_EmptySet, _) -> Some (T_Var(new_var mk_fvar "∅"), [])
  | E_Var (x, _) ->
    let sch = Ctx.find x ctx in
    Some (snd (unmbind sch), [])
  | E_Bind(t, body) ->
    let* (t_ty, t_cnstr) = infer ctx t in
    let (x, u) = unbind body in
    let* (u_ty, u_cnstr) = infer (Ctx.add x (scheme_of_ty t_ty) ctx) u in
    Some (u_ty, t_cnstr @ u_cnstr)
  | E_Abs (B_Forall, _) | E_Abs (B_Exist, _) -> None
  | E_Abs (B_Fun, b) ->
    let (x, body) = unbind b in
    let arg_ty = T_Var(new_var mk_fvar "$") in
    let* (body_ty, body_cnstr) = infer (Ctx.add x (scheme_of_ty arg_ty) ctx) body in
    Some (T_Fun(arg_ty, body_ty), body_cnstr)
  | E_Abs (B_Compr, b) ->
    let (x, body) = unbind b in
    let out_ty = T_Var(new_var mk_fvar "$") in
    let x_ty = T_Adj(-1, out_ty) in
    let* body_cnstr = infer_prop (Ctx.add x (scheme_of_ty x_ty) ctx) body in
    Some (out_ty, body_cnstr)
  | E_App (t, u) ->
    let* (t_ty, t_cnstr) = infer ctx t in
    let* (u_ty, u_cnstr) = infer ctx u in
    let out_ty = T_Var(new_var mk_fvar "out") in
    Some (out_ty, (t_ty, T_Fun(u_ty, out_ty)) :: t_cnstr @ u_cnstr)
  | E_Unary  (_, _) -> None
  | E_Binary (_, _, _) -> None
  | E_Hole _ -> failwith "todo"
and infer_prop (ctx : ctx) (e : expr): cnstr option =
  match e with
  | E_Abs (B_Forall, b) | E_Abs (B_Exist, b) ->
    let (x, body) = unbind b in
    let arg_ty = T_Var(new_var mk_fvar "$") in
    infer_prop (Ctx.add x (scheme_of_ty arg_ty) ctx) body
  | E_Unary  (U_Neg, b) -> infer_prop ctx b
  | E_Binary (B_And, l, r) | E_Binary (B_Or, l, r) | E_Binary (B_Impl, l, r) ->
    let* l_cnstr = infer_prop ctx l in
    let* r_cnstr = infer_prop ctx r in
    Some(l_cnstr @ r_cnstr)
  | E_Binary (B_Eq, l, r) ->
    let* (l_ty, l_cnstr) = infer ctx l in
    let* (r_ty, r_cnstr) = infer ctx r in
    Some((l_ty, r_ty) :: l_cnstr @ r_cnstr)
  | E_Binary (B_In, l, r) ->
    let* (l_ty, l_cnstr) = infer ctx l in
    let* (r_ty, r_cnstr) = infer ctx r in
    Some((T_Adj(-1, l_ty), r_ty) :: l_cnstr @ r_cnstr)
  | _ -> None

let infer_principle ctx e =
  let* (ty, cnstr) = infer ctx e in
  principle_ty ty cnstr

let check =
  infer_principle Ctx.empty


let show_scheme : scheme -> string =
  let rec show (ctx : ctxt) : ty -> string =
    function
    | T_Lit(i) -> string_of_int i
    | T_Var(x) -> name_of x
    | T_Adj(i, t) -> "(" ^ show ctx t ^ " + " ^ string_of_int i ^ ")"
    | T_Fun(l, r) -> show ctx l ^ " → " ^ show ctx r
  in fun s ->
    let (v, t, ctx) = unmbind_in empty_ctxt s in
    (Array.fold_left (fun acc a -> acc ^ " " ^ name_of a) "∀" v) ^ ". " ^ show ctx t

let ast s = Surf_trans01.surf1_of_string s |> Surf_trans12.surf2_of_surf1
let tc s = ast s |> check |> Option.map show_scheme
