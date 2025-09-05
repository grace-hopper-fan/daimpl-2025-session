import LeanSessionTypes.Recursion.RecursionDefinitions

axiom unliftSessionType {n : Nat} : SessionType (n + 1) → SessionType n

axiom convertCmdIndexBack {A : Type} {n : Nat} {old_index new_index : Nat} {S : SessionType (n + 1)} :
  Cmd A old_index S → Cmd A new_index (unliftSessionType S)

def pop1 {A : Type} {n : Nat} (oldStack : CmdStack (n + 1) A) : CmdStack n A
  | ⟨i, p⟩ =>
    let i : Fin (n + 1) := ⟨i, by omega⟩ -- alter Index in Fin n
    let j := Fin.opposite ⟨i , p⟩  -- Parameter für SessionType

    let ⟨oldSess, oldCmd⟩ := oldStack i
    have h₁ : j = (i.opposite : Nat) := by sorry
    let sess := h₁ ▸ oldSess
    have h₂ : Cmd A ↑i.opposite oldSess = Cmd A ↑j sess := by grind
    let cmd := h₂ ▸ oldCmd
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
