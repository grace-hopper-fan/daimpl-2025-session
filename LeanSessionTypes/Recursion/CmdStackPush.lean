import LeanSessionTypes.Recursion.RecursionDefinitions


def push {S : SessionType n} (oldStack : CmdStack n A) (cmd : Cmd A n S) : CmdStack (n + 1) A
  | 0 => ⟨S, cmd⟩
  | ⟨i + 1, p⟩ =>
    let i : Fin n := ⟨i, by omega⟩ -- alter Index in Fin n
    let j := Fin.opposite ⟨i + 1, p⟩  -- Parameter für SessionType

    let ⟨oldSess, oldCmd⟩ := oldStack i


    -- es macht einen Unterschied, ob hier let oder have benutzt wird
    have h : j = (i.opposite : Nat) := by -- ↑(i.opposite) funktioniert irgendwie nicht, sollte aber eigentlich gleich sein
      simp [Fin.opposite, i, j]
      omega
    let sess := h ▸ oldSess -- Kurzschreibweise für Eq.mp h oldSess

    -- Alternativ:
    --have h₁ : (i.opposite : Nat) = j := by grind [Fin.opposite]
    --let sess := h₁ ▸ oldSess -- Kurzschreibweise für Eq.mp h₁ oldSess

    have h₂ : Cmd A ↑i.opposite oldSess = Cmd A ↑j sess := by grind
    let cmd := h₂ ▸ oldCmd
    ⟨sess, cmd⟩


/-
def push {A : Type} {n : Nat} {S : SessionType n} (alterStack : CmdStack n A) (cmd : Cmd A n S) : CmdStack (n+1) A
| ⟨i + 1, p⟩ =>  -- Für alte Indizes: Hole das Element aus dem alten Stack

    let fin_i: Fin (n) := ⟨i, by omega⟩
    let ⟨old_S, old_cmd⟩ := alterStack fin_i -- altes Stack-Element holen

    -- Beweis, dass die Indizes gleich sind
    let h : toN (opposite ⟨i + 1, p⟩) = toN (opposite fin_i) := by
      simp [toN, opposite, fin_i]
      omega

    let hk :  toN (opposite fin_i) = toN (opposite ⟨i + 1, p⟩) := by
      simp [toN, opposite, fin_i]
      omega

    -- Typ-Cast von old_S auf den gewünschten Typ
    let old_S_casted := Eq.mp (by rw [h]) old_S
    let old_S_uncasted := Eq.mpr (by rw [h]) old_S_casted

    let sess : SessionType (toN (opposite ⟨i + 1, p⟩)) := old_S_casted

    --let h' : ∀ p, old_S = (cast p old_S) :=  sorry

    --let cmd: Cmd A (toN (opposite ⟨i + 1, p⟩)) sess := by simp [h, sess]; rw [h']; exact old_cmd --hier das liegt laut ihm scheinbar an dem dependent Pair, dass er das nicht resolven kann

    let h'' : Cmd A (toN (opposite ⟨i + 1, p⟩)) (Eq.mp (by rw [h]) old_S) = Cmd A (toN (opposite fin_i)) old_S := by
      simp[h]

    let old_cmd_casted := Eq.mp (by rw[h]) old_cmd

    let cmd: Cmd A (toN (opposite ⟨i + 1, p⟩)) sess := by
        simp[h]
        simp[sess]

        exact old_cmd_casted

    ⟨sess, cmd⟩

| ⟨0, p ⟩ =>
    ⟨S, cmd⟩ -- am Index 0 liegt der neue Eintrag, ein Cmd A n S
-/
