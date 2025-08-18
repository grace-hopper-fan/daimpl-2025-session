import LeanSessionTypes.Recursion.RecursionDefinitions

def liftSessionType {n : Nat} : SessionType n → SessionType (n + 1)
| SessionType.Send M S => SessionType.Send M (liftSessionType S)
| SessionType.Recv T S => SessionType.Recv T (liftSessionType S)
| SessionType.Eps => SessionType.Eps
| SessionType.Select Si => SessionType.Select (fun i => liftSessionType (Si i))
| SessionType.Choice Si => SessionType.Choice (fun i => liftSessionType (Si i))
| SessionType.Mu S => SessionType.Mu (liftSessionType S)
| SessionType.Var i => SessionType.Var (Fin.castSucc i)

/-
  noncomputable bedeutet, dass die Funktion nicht zur Laufzeit berechnet werden kann
    → kann aber trotzdem in einem Beweis verwendet werden
-/
axiom convertCmdIndex {A : Type} {n : Nat} {old_index new_index : Nat} {S : SessionType n} :
  Cmd A old_index S → Cmd A new_index (liftSessionType S)

/-
  alte Elemete: Index Verschiebung von (n - 1 - i) → (n - i)
  neues Elemet: Index Konvertierung von n zu 0, da es an Position n eingefügt wird
-/
noncomputable def push {A : Type} {n : Nat} {S : SessionType n} (stack : CmdStack n A) (cmd : Cmd A n S) : CmdStack (n + 1) A :=
  fun i : Fin (n + 1) =>
    if h : i.val < n then
      -- Für alte Indizes: Hole das Element aus dem alten Stack
      let old_i : Fin n := ⟨i.val, h⟩
      let ⟨old_S, old_cmd⟩ := stack old_i

      -- Berechne die Index-Transformation:
      -- Alter Index: toN (opposite old_i) = n - 1 - old_i.val = n - 1 - i.val
      -- Neuer Index: toN (opposite i) = (n+1) - 1 - i.val = n - i.val
      -- Transformation: (n - 1 - i.val) → (n - i.val), also +1

      let old_cmd_index := toN (opposite old_i)  -- n - 1 - i.val
      let new_cmd_index := toN (opposite i)      -- n - i.val

      -- Konvertiere das Kommando mit der Index-Verschiebung
      ⟨liftSessionType old_S, convertCmdIndex old_cmd⟩
    else
      -- Für den neuen Index: Füge das neue Kommando hinzu
      -- Das neue Kommando hat Index n und muss zu Index toN(opposite i) konvertiert werden
      -- Da i.val = n (weil i der letzte Index ist), ist opposite i = (n+1) - 1 - n = 0

      have h_eq : i.val = n := by omega
      let new_cmd_index := toN (opposite i)  -- = 0 (da i.val = n)

      -- Konvertiere das Kommando von Index n zu Index 0
      ⟨liftSessionType S, convertCmdIndex cmd⟩
