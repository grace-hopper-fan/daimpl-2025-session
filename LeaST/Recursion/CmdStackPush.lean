import LeaST.Recursion.RecursionDefinitions

/-
  This function adds a new command and its associated session type to the top of a command stack.
  The new command is added at index 0, and all existing commands are shifted down by one index.
  Also their recursion parameters `n` are adjusted accordingly.
-/
def push {S : SessionType n} (oldStack : CmdStack n A) (cmd : Cmd A n S) : CmdStack (n + 1) A
  | 0 => ⟨S, cmd⟩
  | ⟨i + 1, p⟩ =>
    let m : Fin n := ⟨i, by omega⟩
    let j := Fin.opposite ⟨m + 1, p⟩

    let ⟨oldSess, oldCmd⟩ := oldStack m

    -- it makes a difference whether let or have is used here
    have h : j = (m.opposite : Nat) := by
      simp [Fin.opposite, m, j]
      omega

    let sess := h ▸ oldSess -- Short form for Eq.mp h oldSess

    have h₂ : Cmd A ↑m.opposite oldSess = Cmd A ↑j sess := by grind

    let cmd := h₂ ▸ oldCmd
    ⟨sess, cmd⟩
