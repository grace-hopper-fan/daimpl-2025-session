 import LeanSessionTypes.Recursion.RecursionDefinitions
import LeanSessionTypes.Recursion.CmdStackPop1


private def popMany {A : Type} : (k : Nat) → {n : Nat} → CmdStack (n + k) A → CmdStack n A
| 0, _, stack => stack
| (k + 1), _, stack => popMany k (pop1 stack)

-- @Simon: es macht vom Funktionsheader keinen Sinn, von einem CmdStack 1 A, 1 Element zu entfernen, da dieser Count dann als Fin 1 übergeben werden muss und Fin 1 nur 0 sein kann
def pop {A : Type} {n : Nat} (stack : CmdStack (n + 1) A) (g : Nat) (h : g ≤  (n+1)) : (CmdStack (n + 1 - g) A) :=

  --let i : Fin (n + 1) := ⟨g, by omega⟩

  let target_size := n + 1 - g
  let entries_to_remove := g

  --let target_size := toN (opposite i) + 1
  --let entries_to_remove := n + 1 - ( toN (opposite i) + 1 )

  have h_g: target_size + entries_to_remove = n + 1 := by
    simp [target_size, entries_to_remove]
    omega


  -- Apply the popMany operation with proper type conversion
  let stack_converted : CmdStack (target_size + entries_to_remove) A := by
    rw [h_g]
    exact stack
  popMany entries_to_remove stack_converted
