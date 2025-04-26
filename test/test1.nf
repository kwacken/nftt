let x = empty
let y = { x | x ∉ empty }
let y = { x | empty ∈ empty }
let y z a = { x | let x ≔ empty for _ = x ⇒ ¬ y ∈ empty }

