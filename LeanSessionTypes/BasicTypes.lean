import Lean
import Lean.Elab.Tactic
import Std.Data.HashMap

set_option linter.unusedVariables false

/-!
  Defines the basic types for communication required by session types
-/

-- Supported types for session types
inductive MsgType : Type
| int : MsgType
| bool : MsgType
| string : MsgType
| float : MsgType
| customType: MsgType
deriving Repr

-- um MsgType in Fehlermeldungen ausgeben zu können
instance : ToString MsgType where
  toString
    | MsgType.int        => "int"
    | MsgType.bool       => "bool"
    | MsgType.string     => "string"
    | MsgType.float      => "float"
    | MsgType.customType => "customType"

structure CustomType where
  a : Int
  b : Bool
  c : String

instance : ToString CustomType where
  toString ct := s!"CustomType(a: {ct.a}, b: {ct.b}, c: {ct.c})"

-- The bracket function from the paper
--@[reducible]
def MsgType.denoteMsgType : MsgType → Type
| MsgType.int  => Int
| MsgType.bool => Bool
| MsgType.string => String
| MsgType.float => Float
| MsgType.customType => CustomType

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
| RECV {T: MsgType} {S : SessionType} : (T.denoteMsgType → A → A) → Cmd A S → Cmd A (SessionType.Recv T S) -- empfängt Nachricht, speichert Wert in ApplicationState und gibt den neuen ApplicationState zurück
-- Branching constructs

-- TODO: sollte k nicht ein expliziter Parameter sein?
| SELECT {k : Nat} {Si : Fin k → SessionType} : (i : Fin k) → Cmd A (Si i) → Cmd A (SessionType.Select Si) -- wählt Branch i und führt entsprechendes Kommando aus
| DSELECT {k : Nat} {Si : Fin k → SessionType} : (getl: A → A × Fin k) → ((i : Fin k) → Cmd A (Si i)) → Cmd A (SessionType.Select Si) -- select branch i dynamically
-- TODO: schöner umsetzen, dass k > 0 sein muss
| CHOICE (k : Nat) (h : 0 < k) {Si : Fin k → SessionType} : ((i : Fin k) → Cmd A (Si i)) → Cmd A (SessionType.Choice Si) -- bietet alle Branches an, andere Seite wählt
