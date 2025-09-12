import LeaST.Recursion.RecursionDefinitions
set_option linter.unusedVariables false

/--
  This function removes the top element from a command stack of size `n+1`, resulting in a command stack of size `n`.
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

    have h₂ : Cmd A ↑i.opposite oldSess = Cmd A ↑k sess := by grind

    let cmd := h₂ ▸ oldCmd --Eq.mp (by rw [h₂]) oldCmd
    ⟨sess, cmd⟩

-- this Theorem shows that pop1 decreases the size of the stack
theorem pop1_decreases
 {A : Type} {n : Nat} (h : n >= 1) (s : CmdStack (n+1) A) (st : A) :
  have h : n + 1 = n - 1 + 1 + 1 := by omega -- not true for n = 0

  (⟨n, s, st⟩ : CmdCont A).fst = n ∧

  -- Eq.mp does a cast using the proof h
  (⟨n-1, pop1 (Eq.mp (by rw [h]) s), st⟩ : CmdCont A).fst = n-1 := by
  simp
