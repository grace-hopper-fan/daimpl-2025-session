import Lean
import Lean.Elab.Tactic
import Std.Data.HashMap

/-!
  Hier werden die grundlegenden Typen festgelegt, mit denen die Session Types modelliert werden können
-/

-- Wrapper für den aktuellen Zustand (Belegung) der Variablen
structure ApplicationState (α : Type) where
  --valueX : Int
  --valueY : Int
  --sum : Int
  values : Std.HashMap String α -- alle Variablen des Programmzustands, wenn der Programmierer mehrere Typen haben will, muss er sich selbst um wrapping/unwrapping kümmern

def mkApplicationState (α : Type) (values: List (String × α)) : ApplicationState (α) :=
  ApplicationState.mk (
    values.foldl (init := Std.HashMap.emptyWithCapacity) (fun acc (name, value) => acc.insert name value) -- holds a default of 8 mappings
  )

-- Nachrichtentypen, die in den Session Types verwendet werden können
inductive MsgType
| INT : Int -> MsgType
| BOOL : Bool → MsgType
deriving BEq, Repr

-- Mapping von MsgType zu Lean-Typ
def denoteMsgType : MsgType → Int
| MsgType.INT x    => x
| MsgType.BOOL b   => if b then 1 else 0

-- Konvertierungsfunktionen für MsgType
def toMsgTypeInt (x : Int) : MsgType := MsgType.INT x
def toMsgTypeBool (b : Bool) : MsgType := MsgType.BOOL b

inductive SessionType
| Send   : (Int → MsgType) → SessionType → SessionType
| Recv   : (Int → MsgType) → SessionType → SessionType
| Eps    : SessionType
| Select  : {k : Nat} → (Fin k → SessionType) → SessionType -- es gibt k Alternativen, die gewählt werden können
| Choice  : {k : Nat} → (Fin k → SessionType) → SessionType


-- Cmd beschreib ein Programm für ein Session-Protokoll, das mit einem lokalen Zustand A arbeitet.
inductive Cmd {α} (A: ApplicationState α): SessionType → Type where -- A muss ein ApplicationState sein
| CLOSE : Cmd A SessionType.Eps
| SEND {S : SessionType} : (ApplicationState α → (ApplicationState α × MsgType)) → Cmd A S → Cmd A (SessionType.Send M S)  -- nimmt den application state, extrahiert den  Nachrichtenwert (modifiziert ggf) und schickt das über einen Channel
| RECV {S : SessionType} : (MsgType → ApplicationState α → ApplicationState α) → Cmd A S → Cmd A (SessionType.Recv T S) -- empfängt Nachricht, speichert Wert in ApplicationState und gibt den neuen ApplicationState zurück
-- Branching constructs
| SELECT {k : Nat} {Si : Fin k → SessionType} : (i : Fin k) → Cmd A (Si i) → Cmd A (SessionType.Select Si) -- wählt Branch i und führt entsprechendes Kommando aus
| CHOICE {k : Nat} {Si : Fin k → SessionType} : ((i : Fin k) → Cmd A (Si i)) → Cmd A (SessionType.Choice Si) -- bietet alle Branches an, andere Seite wählt
