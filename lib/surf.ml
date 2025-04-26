open Location

type id = string * loc
[@@deriving show]
type u_op = U_Neg
[@@deriving show]

type b_op = B_Eq | B_In | B_And | B_Or | B_Impl
[@@deriving show]

type const = C_EmptySet
[@@deriving show]

type quant = B_Fun | B_Compr | B_Forall | B_Exist
[@@deriving show]
