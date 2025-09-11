import LeanSessionTypes.Recursion.RecursionDefinitions
set_option linter.unusedVariables false

/--
  This function removes the top element from a command stack of size n+1, resulting in a command stack of size n.
  The element at the top of the stack is at index 0, so after popping, the element that was at index 1 will now be at index 0, and so on.
-/
def pop1  {n : Nat} (oldStack : CmdStack (n + 1) A) : CmdStack n A
  | ⟨i, p⟩ =>

    let k := Fin.opposite ⟨i, p⟩
    let i : Fin (n + 1) := ⟨i + 1, by omega⟩

    let ⟨oldSess, oldCmd⟩ := oldStack i

    have h : k = (i.opposite : Nat) := by
      simp [k, i, Fin.opposite]
      omega
    let sess := h ▸ oldSess

    -- Alternativ:
    --have h₁ : (i.opposite : Nat) = k := by grind [Fin.opposite]
    --let sess := h₁ ▸ oldSess --Eq.mp (by rw [h₁]) oldSess

    have h₂ : Cmd A ↑i.opposite oldSess = Cmd A ↑k sess := by grind

    let cmd := h₂ ▸ oldCmd --Eq.mp (by rw [h₂]) oldCmd

    -- Funktionieren beide einzeln, aber nicht zusammen:
    --let sess := Eq.mp (by grind [Fin.opposite]) oldSess
    --let cmd := Eq.mp (by grind [Fin.opposite]) oldCmd

    ⟨sess, cmd⟩

-- dieses Theorem zeigt, dass pop1 den Stack verkleinert
-- dafür muss uns jetzt aber leider jemand einen Beweis übergeben
theorem pop1_decreases
 {A : Type} {n : Nat} (h : n >= 1) (s : CmdStack (n+1) A) (st : A) :
  have h : n + 1 = n - 1 + 1 + 1 := by omega -- nicht für n=0 wahr

  (⟨n, s, st⟩ : CmdCont A).fst = n ∧

  -- Eq.mp macht cast mit Hilfe von Beweis h
  (⟨n-1, pop1 (Eq.mp (by rw [h]) s), st⟩ : CmdCont A).fst = n-1 := by
  simp
