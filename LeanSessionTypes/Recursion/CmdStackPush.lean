import LeanSessionTypes.Recursion.RecursionDefinitions


def push {S : SessionType n} (oldStack : CmdStack n A) (cmd : Cmd A n S) : CmdStack (n + 1) A
  | 0 => ⟨S, cmd⟩
  | ⟨i + 1, p⟩ =>
    let m : Fin n := ⟨i, by omega⟩ -- alter Index in Fin n
    let j := Fin.opposite ⟨m + 1, p⟩  -- Parameter für SessionType

    let ⟨oldSess, oldCmd⟩ := oldStack m


    -- es macht einen Unterschied, ob hier let oder have benutzt wird
    have h : j = (m.opposite : Nat) := by -- ↑(i.opposite) funktioniert irgendwie nicht, sollte aber eigentlich gleich sein
      simp [Fin.opposite, m, j]
      omega

    let sess := h ▸ oldSess -- Kurzschreibweise für Eq.mp h oldSess

    -- Alternativ:
    --have h₁ : (m.opposite : Nat) = j := by grind [Fin.opposite]
    --let sess := h₁ ▸ oldSess -- Kurzschreibweise für Eq.mp h₁ oldSess

    have h₂ : Cmd A ↑m.opposite oldSess = Cmd A ↑j sess := by grind

    let cmd := h₂ ▸ oldCmd
    ⟨sess, cmd⟩
