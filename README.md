# New Foundations Type Theory

A simple type checker for new foundations (set theory) definitions.
Stratification requirements become ML-style polymorphic schemes.

Supports file and `--repl` modes.

```
-- Declarations and comprehension
let ι A = { x | A = x }

-- Rich syntax
let 𝒫 A = { x | ∀ u. u ∈ x ⇒ u ∈ A }

-- Inductive sets
let Ind = { A | zero ∈ A ∧ (∀ x. x ∈ succ A ⇒ x ∈ A) }

-- Set of all natural numbers (the objects which belong to all inductive sets)
let ℕ   = ⋂ Ind

-- Holes print inferred context
-- Here, e.g.
--   𝒫 : forall u, ((u +1) → (u +2))
let emit = _
```

See test files for examples of usage.
