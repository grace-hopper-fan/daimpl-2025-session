import Lean
import Lean.Elab.Tactic
import Std.Data.HashMap

set_option linter.unusedVariables false

/-!
  Defines the basic types for communication required by session types
-/

-- Supported types for session types
inductive MsgType
| INT : Int -> MsgType
| BOOL : Bool → MsgType

--| INT : MsgType
--| BOOL : MsgType
deriving BEq, Repr

def denoteMsgType : MsgType → Int
| MsgType.INT x    => x
| MsgType.BOOL b   => if b then 1 else 0

-- Helper functions for converting to MsgType
def toMsgTypeInt (x : Int) : MsgType := MsgType.INT x
def toMsgTypeBool (b : Bool) : MsgType := MsgType.BOOL b

-- Mapping from MsgType to Lean types
/-def denoteMsgType : MsgType -> Type
| MsgType.INT   => Int
| MsgType.BOOL   => Bool
-/

namespace SessionType

inductive SessionType
| Send   : (Int → MsgType) → SessionType → SessionType
| Recv   : (Int → MsgType) → SessionType → SessionType
| Eps    : SessionType
| Select  : {k : Nat} → (Fin k → SessionType) → SessionType -- es gibt k Alternativen, die gewählt werden können
| Choice  : {k : Nat} → (Fin k → SessionType) → SessionType

def dualSession : SessionType → SessionType → Bool
  | SessionType.Eps, SessionType.Eps => true
  | SessionType.Send f1 s1, SessionType.Recv f2 s2 =>
      dualSession s1 s2
  | SessionType.Recv f1 s1, SessionType.Send f2 s2 =>
      dualSession s1 s2
  | SessionType.Select f1, SessionType.Choice f2 =>
      true
      --(∀ i, ∀ j, i == j ∧ dualSession (f1 i) (f2 i))
  | SessionType.Choice f1, SessionType.Select f2 =>
      true
  | _, _ => false

end SessionType

open SessionType
-- Cmd describes a program for a session type that works with a local application state.
inductive Cmd (A: Type): SessionType → Type where -- A is an ApplicationState
| CLOSE : Cmd A SessionType.Eps
| SEND {S : SessionType} : (A → (A × MsgType)) → Cmd A S → Cmd A (SessionType.Send M S)  -- nimmt den application state, extrahiert den  Nachrichtenwert (modifiziert ggf) und schickt das über einen Channel
| RECV {S : SessionType} : (MsgType → A → A) → Cmd A S → Cmd A (SessionType.Recv T S) -- empfängt Nachricht, speichert Wert in ApplicationState und gibt den neuen ApplicationState zurück
-- Branching constructs
| SELECT {k : Nat} {Si : Fin k → SessionType} : (i : Fin k) → Cmd A (Si i) → Cmd A (SessionType.Select Si) -- wählt Branch i und führt entsprechendes Kommando aus
| DSELECT {k : Nat} {Si : Fin k → SessionType} : (getl: A → A × Fin k) → ((i : Fin k) → Cmd A (Si i)) → Cmd A (SessionType.Select Si) -- select branch i dynamically
-- TODO: schöner umsetzen, dass k > 0 sein muss
| CHOICE (k : Nat) (h : 0 < k) {Si : Fin k → SessionType} : ((i : Fin k) → Cmd A (Si i)) → Cmd A (SessionType.Choice Si) -- bietet alle Branches an, andere Seite wählt
