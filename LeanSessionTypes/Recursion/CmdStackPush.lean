import LeanSessionTypes.Recursion.RecursionDefinitions

-- Zusätzliches Axiom für die Session-Typ-Konvertierung
axiom convertSessionType {old_level new_level : Nat} : SessionType old_level → SessionType new_level

-- Zusätzliches Axiom für die Cmd-Konvertierung mit beliebigen Session-Typen
axiom convertCmd {old_level new_level} {A : Type} {old_index new_index : Nat} {old_S : SessionType old_level} {new_S : SessionType new_level} :
  Cmd A old_index old_S → Cmd A new_index new_S

noncomputable def push {A : Type} {n : Nat} {S : SessionType n} (alterStack : CmdStack n A) (cmd : Cmd A n S) : CmdStack (n+1) A :=
  fun i : Fin (n + 1) =>
    if h : i.val < n then
      -- Für alte Indizes: Hole das Element aus dem alten Stack
      let old_i : Fin n := ⟨i.val, h⟩
      let ⟨old_S, old_cmd⟩ := alterStack old_i

        -- Beweise, dass die Index-Transformation korrekt ist
      have old_level : Nat := toN (opposite old_i)  -- n - 1 - i.val
      have new_level : Nat := toN (opposite i)      -- (n + 1) - 1 - i.val = n - i.val

      -- Beweis: new_level = old_level + 1
      have h_eq : new_level = old_level + 1 := by
        sorry -- ERROR :(

      ⟨convertSessionType old_S, convertCmd old_cmd⟩

    else
      have h_eq : i.val = n := by omega
      let target_level : Nat := toN (opposite i)

      ⟨convertSessionType S, convertCmd cmd⟩
