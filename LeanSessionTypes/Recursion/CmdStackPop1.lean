import LeanSessionTypes.Recursion.RecursionDefinitions

def pop1 {A : Type} {n : Nat} (oldStack : CmdStack (n + 1) A) : CmdStack n A
  | ⟨i, p⟩ =>
    let k := Fin.opposite ⟨i, p⟩ -- j muss Fin n sein
    let i : Fin (n + 1) := ⟨i + 1, by omega⟩ -- was jetzt an der Stelle 1 ist, war vorher an der Stelle 2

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

/-
    let fin_i : Fin (n + 1) := ⟨i + 1, by omega⟩
    let ⟨old_S, old_cmd⟩ := alterStack fin_i

    -- Schritt 1: Beweis, dass die Indizes gleich sind
    let h : toN (opposite ⟨i, p⟩) = toN (opposite fin_i) := by
      simp [toN, opposite, fin_i]
      omega

    -- Schritt 2: Typ-Cast von old_S auf den gewünschten Typ
    let old_S_casted := Eq.mp (by rw [h]) old_S

    -- Schritt 3: Zuweisung zu sess
    let sess : SessionType (toN (opposite ⟨i, p⟩)) := old_S_casted

    let cmd_casted := Eq.mp (by sorry) old_cmd

    let cmd: Cmd A (toN (opposite ⟨i, p⟩)) sess := by
      simp[h]
      simp[sess]
      simp[old_S_casted]

      exact cmd_casted

    ⟨sess, cmd⟩
-/
