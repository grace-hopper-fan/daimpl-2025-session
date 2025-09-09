import LeanSessionTypes.Recursion.RecursionDefinitions
import LeanSessionTypes.Recursion.CmdStackPop1


private def popMany {A : Type} : (k : Nat) → {n : Nat} → CmdStack (n + k) A → CmdStack n A
| 0, _, stack => stack
| (k + 1), _, stack => popMany k (pop1 stack)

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

def pop {A : Type} {n : Nat} : (stack : CmdStack (n + 1) A) → (i : Fin (n + 1)) → CmdStack (toN (opposite i) + 1) A
| stack, 0 => stack  -- If i is 0, keep the entire stack
| stack, ⟨k+1, p⟩ =>
    let entries_to_remove := (k + 1)  -- Number of entries to remove from the top
    let target_size := (n + 1) - entries_to_remove  -- New size after removal


    have h_eq : target_size + entries_to_remove = n + 1 := by
      simp [target_size, entries_to_remove]
      omega

    let poppedStack := pop1 stack  -- Remove the top element
      let l : Fin (n) := ⟨k, by omega⟩
      have h_n : target_size + k = n := by
        simp [target_size, opposite]
        omega

    --let convertedStack : CmdStack (target_size + entries_to_remove - 1) A := by
     -- rw [h_eq]
      --exact poppedStack

    let convertedStack : CmdStack (target_size + k) A := by
      rw [h_n]
      exact poppedStack


    let convertedK : Fin (target_size + k) := by
      rw [h_n]
      exact l

    pop convertedStack convertedK


  -- Apply the popMany operation with proper type conversion
  --let stack_converted : CmdStack (target_size + entries_to_remove) A := by
   -- rw [h_eq]
   -- exact stack
  --popMany entries_to_remove stack_converted

/-
  let entries_to_remove := toN (i)
  let act_size := n + 1
  let target_size := act_size - entries_to_remove

  -- Ensure that target_size is valid (≤ n + 1)
  have h_valid : target_size ≤ n + 1 := by
    simp [target_size]
    omega

  -- Prove that removing entries_to_remove from n+1 gives target_size
  have h_eq : target_size + entries_to_remove = n + 1 := by
    simp [target_size, entries_to_remove]
    omega

  popMany entries_to_remove stack
.-/
