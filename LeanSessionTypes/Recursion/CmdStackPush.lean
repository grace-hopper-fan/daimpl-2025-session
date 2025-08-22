import LeanSessionTypes.Recursion.RecursionDefinitions

-- Zusätzliches Axiom für die Session-Typ-Konvertierung
axiom convertSessionType {old_level new_level : Nat} : SessionType old_level → SessionType new_level

-- Zusätzliches Axiom für die Cmd-Konvertierung mit beliebigen Session-Typen
axiom convertCmd {old_level new_level} {A : Type} {old_index new_index : Nat} {old_S : SessionType old_level} {new_S : SessionType new_level} :
  Cmd A old_index old_S → Cmd A new_index new_S

noncomputable def push {A : Type} {n : Nat} {S : SessionType n} (alterStack : CmdStack n A) (cmd : Cmd A n S) : CmdStack (n+1) A
| ⟨i + 1, p⟩ =>
   -- Für alte Indizes: Hole das Element aus dem alten Stack

    let fin_i: Fin (n) := ⟨i, by omega⟩
    let ⟨old_S, old_cmd⟩ := alterStack fin_i

    let h:   toN (opposite ⟨i + 1, p⟩) = toN (opposite fin_i) := by simp [opposite, toN, fin_i]; omega

    let ses: SessionType (toN (opposite ⟨i + 1, p⟩)) := by rw [h]; exact old_S
    let h' : ∀ p, old_S = (cast p old_S) :=  sorry
    let cmd: Cmd A (toN (opposite ⟨i + 1, p⟩)) ses := by simp [h, ses]; rw [h']; exact old_cmd --hier das liegt laut ihm scheinbar an dem dependent Pair, dass er das nicht resolven kann

    ⟨ses, cmd⟩
| ⟨0, p ⟩ =>
    --have h_eq : i.val = n := by omega
    --let target_level : Nat := toN (opposite i)

    ⟨S, cmd⟩
