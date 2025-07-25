import Lean
import Lean.Elab.Tactic
import Std.Data.HashMap

/-!
  Defines the basic types for communication required by session types
-/

-- Wrapper for the current state of the application
structure ApplicationState (α : Type) where
  values : Std.HashMap String α
  -- all variables of the application sttate, currently we only support string, so the user has to handle wrapping and unwrapping by himself

def mkApplicationState (α : Type) (values: List (String × α)) : ApplicationState (α) :=
  ApplicationState.mk (
    values.foldl (init := Std.HashMap.emptyWithCapacity) (fun acc (name, value) => acc.insert name value) -- holds a default of 8 mappings
  )

-- Supported types for session types
inductive MsgType
| INT : Int -> MsgType
| BOOL : Bool → MsgType
deriving BEq, Repr

-- Mapping from MsgType to Lean types
def denoteMsgType : MsgType → Int
| MsgType.INT x    => x
| MsgType.BOOL b   => if b then 1 else 0

-- Helper functions for converting to MsgType
def toMsgTypeInt (x : Int) : MsgType := MsgType.INT x
def toMsgTypeBool (b : Bool) : MsgType := MsgType.BOOL b

/--
  Hilfsfunktion, die den Nachfolger von `n` berechnet.
-/
def suc (n : Nat) : Nat := n + 1

/--
  `n` gibt die Anzahl der Typvariablen im Scope an
-/
inductive SessionType: Nat -> Type where
| Send {n}   : (Int → MsgType) → SessionType n → SessionType n
| Recv {n}   : (Int → MsgType) → SessionType n → SessionType n
| Eps {n}    : SessionType n
| Select {n}  : {k : Nat} → (Fin k → SessionType n) → SessionType n
| Choice {n}  : {k : Nat} → (Fin k → SessionType n) → SessionType n
| Var {n}    : Fin n → SessionType n
| Mu {n}     : SessionType (Nat.succ n) → SessionType n -- im Paper stand hier (succ n) statt (n + 1)


-- Cmd describes a program for a session type that works with a local application state.
inductive Cmd (n : Nat) (A: Type): SessionType n → Type where -- A is an ApplicationState
| CLOSE : Cmd n A SessionType.Eps
| SEND {S : SessionType n} : (A → (A × MsgType)) → Cmd n A S → Cmd n A (SessionType.Send M S)  -- nimmt den application state, extrahiert den  Nachrichtenwert (modifiziert ggf) und schickt das über einen Channel
| RECV {S : SessionType n} : (MsgType → A → A) → Cmd n A S → Cmd n A (SessionType.Recv T S) -- empfängt Nachricht, speichert Wert in ApplicationState und gibt den neuen ApplicationState zurück
-- Branching constructs
| SELECT {k : Nat} {Si : Fin k → SessionType n} : (i : Fin k) → Cmd n A (Si i) → Cmd n A (SessionType.Select Si) -- wählt Branch i und führt entsprechendes Kommando aus
| DSELECT {k : Nat} {Si : Fin k → SessionType n} : (getl: A → A × Fin k) → ((i : Fin k) → Cmd n A (Si i)) → Cmd n A (SessionType.Select Si) -- select branch i dynamically
-- TODO: schöner umsetzen, dass k > 0 sein muss
| CHOICE (k : Nat) (h : 0 < k) {Si : Fin k → SessionType n} : ((i : Fin k) → Cmd n A (Si i)) → Cmd n A (SessionType.Choice Si) -- bietet alle Branches an, andere Seite wählt
| LOOP : Cmd n A S → Cmd n A (SessionType.Mu S)-- führt ein Kommando solange aus, bis der Client schließt
| CONTINUE : (i : Fin n) → Cmd n A (SessionType.Var i)
