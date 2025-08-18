import LeanSessionTypes.Recursion.RecursionDefinitions
import LeanSessionTypes.Recursion.CmdStackPop1

/--
Axiom for repeatedly applying pop1 operation k times.
This removes k entries from the front of the stack.
-/
axiom popMany {A : Type} : (k m : Nat) → CmdStack (m + k) A → CmdStack m A

/--
The main pop function removes entries from position 0 to position n - toN(opposite i).
The result has size toN(opposite i) + 1, keeping entries from position n - toN(opposite i) + 1 to n.

Conceptually:
- Original stack has positions: [0, 1, 2, ..., n]
- For index i, opposite i = n - i
- We want to keep positions from (n - (n - i)) + 1 = i + 1 to n
- This gives us a stack of size n - i = toN(opposite i) + 1

Example: If n = 4 and i = 1, then opposite i = 3, so we keep positions [4] and get size 1.
         If n = 4 and i = 3, then opposite i = 1, so we keep positions [2, 3, 4] and get size 3.
-/
noncomputable def pop {A : Type} {n : Nat} (stack : CmdStack (n + 1) A) (i : Fin (n + 1)) : CmdStack (toN (opposite i) + 1) A :=
  let target_size := toN (opposite i) + 1
  let entries_to_remove := n + 1 - target_size

  -- Ensure that target_size is valid (≤ n + 1)
  have h_valid : target_size ≤ n + 1 := by
    simp [target_size]
    have h_bound : toN (opposite i) < n + 1 := (opposite i).isLt
    omega

  -- Prove that removing entries_to_remove from n+1 gives target_size
  have h_eq : target_size + entries_to_remove = n + 1 := by
    simp [target_size, entries_to_remove]
    omega

  -- Apply the popMany operation with proper type conversion
  have stack_converted : CmdStack (target_size + entries_to_remove) A := by
    rw [h_eq]
    exact stack
  popMany entries_to_remove target_size stack_converted
