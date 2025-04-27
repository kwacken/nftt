-- Universal Set
let V     = { x | x = x }

-- Standard
let ∪ A B = { x | x ∈ A ∨ x ∈ B }
let ∩ A B = { x | x ∈ A ∧ x ∈ B }
let - A   = { x | x ∉ A }
let ⋃ A  = { x | ∃ X. x ∈ X ∧ X ∈ A }
let ⋂ A  = { x | ∀ X. x ∈ X ∧ X ∈ A }
let diff A B = { x | x ∈ A ∧ x ∉ B }

-- Singleton
let ι A = { x | A = x }

-- Powerset
let 𝒫 A = { x | ∀ u. u ∈ x ⇒ u ∈ A }

-- Apply the function to the elements of a set
let img f A = { a | ∃ x. a = f x ∧ x ∈ A }

-- Aka 𝒫₁{A}
let I A = img ι A

-- Kuratowski pair
let kpair A B = { x | x = ι A ∨ x = ∪ (ι A) (ι B) }

-- Set of all empty sets
let zero = ι ∅

-- Set of all singletons
let one  = I V

-- Add an element which is not currently inside, going from sets of size n to size n+1
let succ A = { y | ∃ a x. y = ∪ a (ι x) ∧ a ∈ A ∧ x ∉ a }
-- Given a set of size n in A, a
-- Find an element not in a, x
-- Add it in
-- All sets of A but with a new element added in, making them size n+1

let pred A = { y | ∃ a x. y = diff a (ι x) ∧ (∪ a (ι x)) ∈ A ∧ x ∈ a }

-- Inductive sets
let Ind = { A | zero ∈ A ∧ (∀ x. x ∈ succ A ⇒ x ∈ A) }

-- Set of all natural numbers (the objects which belong to all inductive sets)
let ℕ   = ⋂ Ind

-- All finite sets
let Fin = ⋃ ℕ


---- Quine pair
let σ  A = { x | (A ∉ ℕ ⇒ x ∈ A) ∨ (A ∈ ℕ ⇒ x ∈ succ A) }
let σ1 z = img σ z
let σ2 z = ∪ (img σ z) (ι zero)

let pair x y = ∪ (img σ1 x) (img σ2 y)


let emit = _
