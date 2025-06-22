import Lean
import Lean.Elab.Tactic

/-!
  Hier werden die grundlegenden Typen festgelegt, mit denen die Session Types modelliert werden können
-/

-- Wrapper für den aktuellen Zustand (Belegung) der Variablen
structure ApplicationState where
  valueX : Int  -- Erstmal nur eine Variable möglich, hier muss man schauen wir man variable Anzahl speichern kann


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
| Send   : (Int → MsgType) → SessionType → SessionType -- das mussten wir von MsgType ... auf (Int → MsgType) ändern wegen dem Fehler, den ich auf Discord erklärt hab
| Recv   : (Int → MsgType) → SessionType → SessionType
| Eps    : SessionType
| Choice : SessionType → SessionType → SessionType
| Offer  : SessionType → SessionType → SessionType
--deriving BEq, Repr -- Repr ist nötig, damit man das richtig ausgeben kann

-- Cmd beschreib ein Programm für ein Session-Protokoll, das mit einem lokalen Zustand A arbeitet.
inductive Cmd (A: ApplicationState): SessionType → Type where -- A muss ein ApplicationState sein
| CLOSE : Cmd A SessionType.Eps
| SEND {S : SessionType} : (ApplicationState → (ApplicationState × MsgType)) → Cmd A S → Cmd A (SessionType.Send M S)  -- nimmt den application state, extrahiert den  Nachrichtenwert (modifiziert ggf) und schickt das über einen Channel
| RECV {S : SessionType} : (MsgType → ApplicationState → ApplicationState) → Cmd A S → Cmd A (SessionType.Recv T S) -- empfängt Nachricht, speichert Wert in ApplicationState und gibt den neuen ApplicationState zurück

-- so würde es theoretisch 1:1 dem Paper entsprechen, damit hat aber der Aufruf von primSend beispielsweise im exec in Interpreter.lean nicht funktioniert
--| SEND {T : MsgType} {S : SessionType} : (A → (A × MsgTypeDenote T)) → Cmd A S → Cmd A (SessionType.Send T S)
--| RECV {T : MsgType} {S : SessionType} : (MsgTypeDenote T → A → A) → Cmd A S → Cmd A (SessionType.Recv T S)
