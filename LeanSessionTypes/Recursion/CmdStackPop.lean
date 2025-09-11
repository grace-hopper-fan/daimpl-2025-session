import LeanSessionTypes.Recursion.RecursionDefinitions
import LeanSessionTypes.Recursion.CmdStackPop1

/--
  Helper function that removes k entries from the top of a CmdStack by calling pop1 k times.
-/
private def popMany {A : Type} : (k : Nat) → {n : Nat} → CmdStack (n + k) A → CmdStack n A
| 0, _, stack => stack
| (k + 1), _, stack => popMany k (pop1 stack)

/--
  Removes the top `i+1` entries from the given `CmdStack` of size `n+1`, resulting in a CmdStack of size `(n-i-1)`, if `n` ≥ 1.
  By removing `i+1` entries, we ensure that if `n` = 1, we can still pop the top entry, eventough `i` can only be 0 in that case.
-/
def pop {A : Type} {n : Nat} (stack : CmdStack (n + 1) A) (i : Fin (n + 1)) : CmdStack (i.opposite + 1) A :=

  -- Calculate the number of entries to remove
  let target_size := (i.opposite).val + 1
  let entries_to_remove := n + 1 - target_size

  -- Prove that removing entries_to_remove from n+1 gives target_size
  have h_eq : target_size + entries_to_remove = n + 1 := by
    simp [target_size, entries_to_remove]
    omega

  let stack_converted : CmdStack (target_size + entries_to_remove) A := by
    rw [h_eq]
    exact stack
  popMany entries_to_remove stack_converted
