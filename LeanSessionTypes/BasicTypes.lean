import Lean
import Lean.Elab.Tactic

/-!
  Hier werden die grundlegenden Typen festgelegt, mit denen die Session Types modelliert werden können
-/

inductive MsgType -- TODO: genauer einschränken, welche Typen versendet werden dürfen
| A
| B
deriving BEq

inductive SessionType
| Send   : MsgType → SessionType → SessionType
| Recv   : MsgType → SessionType → SessionType
| Eps    : SessionType
| Choice : SessionType → SessionType → SessionType
| Offer  : SessionType → SessionType → SessionType
| Rec    : SessionType → SessionType
| Var    : Nat → SessionType
deriving BEq
