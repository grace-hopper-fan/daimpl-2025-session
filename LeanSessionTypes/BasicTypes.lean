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

inductive MsgType : Type
| int : MsgType
| bool : MsgType
deriving Repr


-- The bracket function from the paper
@[reducible]
def MsgType.denoteMsgType : MsgType → Type
| MsgType.int  => Int
| MsgType.bool => Bool

def myIntMsg : MsgType := MsgType.int
def myIntValue : MsgType.int.denoteMsgType := 42  -- Typ ist Int


/--
  `n` gibt die Anzahl der Typvariablen im Scope an
-/
inductive SessionType where
| Send   : MsgType → SessionType → SessionType
| Recv   : MsgType → SessionType → SessionType
| Eps    : SessionType
| Select  : {k : Nat} → (Fin k → SessionType) → SessionType
| Choice  : {k : Nat} → (Fin k → SessionType) → SessionType

-- Cmd describes a program for a session type that works with a local application state.
inductive Cmd (A: Type): SessionType → Type where -- A is an ApplicationState
| CLOSE : Cmd A SessionType.Eps
| SEND {T: MsgType} {S : SessionType} : (A → (A × T.denoteMsgType)) → Cmd A S → Cmd A (SessionType.Send T S)  -- nimmt den application state, extrahiert den  Nachrichtenwert (modifiziert ggf) und schickt das über einen Channel
| RECV {S : SessionType} : (T.denoteMsgType → A → A) → Cmd A S → Cmd A (SessionType.Recv T S) -- empfängt Nachricht, speichert Wert in ApplicationState und gibt den neuen ApplicationState zurück
-- Branching constructs
| SELECT {k : Nat} {Si : Fin k → SessionType} : (i : Fin k) → Cmd A (Si i) → Cmd A (SessionType.Select Si) -- wählt Branch i und führt entsprechendes Kommando aus
| DSELECT {k : Nat} {Si : Fin k → SessionType} : (getl: A → A × Fin k) → ((i : Fin k) → Cmd A (Si i)) → Cmd A (SessionType.Select Si) -- select branch i dynamically
-- TODO: schöner umsetzen, dass k > 0 sein muss
| CHOICE (k : Nat) (h : 0 < k) {Si : Fin k → SessionType} : ((i : Fin k) → Cmd A (Si i)) → Cmd A (SessionType.Choice Si) -- bietet alle Branches an, andere Seite wählt
