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
| SessionType
deriving BEq, Repr

inductive SessionType
| Send   : MsgType → SessionType → SessionType
| Recv   : MsgType → SessionType → SessionType
| Eps    : SessionType
| Choice : SessionType → SessionType → SessionType
| Offer  : SessionType → SessionType → SessionType
deriving BEq, Repr -- Repr ist nötig, damit man das richtig ausgeben kann
