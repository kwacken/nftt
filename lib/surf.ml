type 'a id = 'a * string
[@@deriving show { with_path = false }]

type u_op = U_Neg
[@@deriving show { with_path = false }]

type b_op = B_Eq | B_In | B_And | B_Or | B_Impl
[@@deriving show { with_path = false }]

type const = C_EmptySet
[@@deriving show { with_path = false }]

type quant = Q_Fun | Q_Compr | Q_Forall | Q_Exist
[@@deriving show { with_path = false }]
