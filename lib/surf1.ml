open Surf

type 'a expr =
  | E_Const  of 'a * const
  | E_Var    of 'a id
  | E_Bind   of 'a * 'a id * 'a expr * 'a expr
  | E_Abs    of 'a * quant * 'a id * 'a expr
  | E_App    of 'a * 'a expr * 'a expr
  | E_Unary  of 'a * u_op * 'a expr
  | E_Binary of 'a * b_op * 'a expr * 'a expr
  | E_Hole   of 'a
[@@deriving show { with_path = false } ]

type 'a prog = 'a expr
[@@deriving show]

let const : const -> 'a -> 'a expr =
  fun c a -> E_Const(a, c)

let var : string -> 'a -> 'a expr =
  fun c a -> E_Var(a, c)

let bind : 'a id -> 'a expr -> 'a expr -> 'a -> 'a expr =
  fun x e b a -> E_Bind(a, x, e, b)

let mbind : ('a id * 'a expr) list -> 'a expr -> 'a -> 'a expr =
  fun ls b a -> List.fold_right (fun (x, e) acc -> bind x e acc a) ls b

let abs : quant -> 'a id -> 'a expr -> 'a -> 'a expr =
  fun q x e a -> E_Abs(a, q, x, e)

let mabs : quant -> 'a id list -> 'a expr -> 'a -> 'a expr =
  fun q ls e a -> List.fold_right (fun x e -> abs q x e a) ls e

let app : 'a expr -> 'a expr -> 'a -> 'a expr =
  fun e1 e2 a -> E_App(a, e1, e2)

let mapp : 'a expr -> 'a expr list -> 'a -> 'a expr =
  fun e1 e2 a -> List.fold_left (fun acc e -> app acc e a) e1 e2

let unary : u_op -> 'a expr -> 'a -> 'a expr =
  fun op e a -> E_Unary(a, op, e)

let binary : b_op -> 'a expr -> 'a expr -> 'a -> 'a expr =
  fun op e1 e2 a -> E_Binary(a, op, e1, e2)

let hole : 'a -> 'a expr =
  fun a -> E_Hole(a)

let meta_of_expr : 'a expr -> 'a =
  function
  | E_Const(a, _) -> a
  | E_Var(a, _) -> a
  | E_Bind(a, _, _, _) -> a
  | E_Abs(a, _, _, _) -> a
  | E_App(a, _, _) -> a
  | E_Unary(a, _, _) -> a
  | E_Binary(a, _, _, _) -> a
  | E_Hole(a) -> a

let prog_of_list : ('a id * 'a expr) list -> 'a -> 'a prog =
  function
  | []           -> hole
  | (_::_) as ls -> fun _ ->
    List.(fold_right
            (fun (x, e) acc ->
               bind x e acc (Location.compose (fst x) (meta_of_expr acc))
            )
            ls
            (E_Var (fst (hd (rev ls)))))


