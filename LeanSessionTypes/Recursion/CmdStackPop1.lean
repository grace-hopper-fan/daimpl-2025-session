import LeanSessionTypes.Recursion.RecursionDefinitions

axiom unliftSessionType {n : Nat} : SessionType (n + 1) → SessionType n

axiom convertCmdIndexBack {A : Type} {n : Nat} {old_index new_index : Nat} {S : SessionType (n + 1)} :
  Cmd A old_index S → Cmd A new_index (unliftSessionType S)

noncomputable def pop1 {A : Type} {n : Nat} (stack : CmdStack (n + 1) A) : CmdStack n A :=
  fun i : Fin n =>
    -- Mappe i : Fin n zu extended_i : Fin (n + 1)
    let extended_i : Fin (n + 1) := Fin.castSucc i
    let ⟨lifted_S, lifted_cmd⟩ := stack extended_i

    -- Konvertiere zurück: unlift den SessionType und konvertiere den Command-Index
    -- Index-Transformation rückgängig: (n - i.val) → (n - 1 - i.val)
    ⟨unliftSessionType lifted_S, convertCmdIndexBack lifted_cmd⟩
