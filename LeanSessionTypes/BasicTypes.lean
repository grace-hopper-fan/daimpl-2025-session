import Lean
import Lean.Elab.Tactic

/-!
  Hier werden die grundlegenden Typen festgelegt, mit denen die Session Types modelliert werden können
-/

-- Nachrichtentypen, die in den Session Types verwendet werden können
inductive MsgType -- TODO: genauer einschränken, welche Typen versendet werden dürfen
| Int
| Bool
| String
| Unit
| Nat
deriving BEq, Repr

inductive SessionType
| Send   : MsgType → SessionType → SessionType
| Recv   : MsgType → SessionType → SessionType
| Eps    : SessionType
| Choice : SessionType → SessionType → SessionType
| Offer  : SessionType → SessionType → SessionType
deriving BEq, Repr -- Repr ist nötig, damit man das richtig ausgeben kann

-- Mapping von MsgType zu Lean-Typ
def MsgTypeDenote : MsgType → Type
| MsgType.Int    => Int
| MsgType.Bool   => Bool
| MsgType.String => String
| MsgType.Unit   => Unit
| MsgType.Nat    => Nat

-- Cmd beschreib ein Programm für ein Session-Protokoll, das mit einem lokalen Zustand A arbeitet.
inductive Cmd (A : Type) : SessionType → Type where
| CLOSE : Cmd A SessionType.Eps
| SEND {T : MsgType} {S : SessionType} : (A → (A × MsgTypeDenote T)) → Cmd A S → Cmd A (SessionType.Send T S)
| RECV {T : MsgType} {S : SessionType} : ((MsgTypeDenote T) → A → A) → Cmd A S → Cmd A (SessionType.Recv T S)
