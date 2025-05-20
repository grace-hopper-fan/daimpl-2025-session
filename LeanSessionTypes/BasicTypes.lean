import Lean
import Lean.Elab.Tactic

/-!
  Hier werden die grundlegenden Typen festgelegt, mit denen die Session Types modelliert werden können
-/

inductive SessionType
| Send   : Type → SessionType → SessionType -- TODO: genauer einschränken, welche Typen versendet werden dürfen
| Recv   : Type → SessionType → SessionType
| Eps    : SessionType
| Choice : SessionType → SessionType → SessionType
| Offer  : SessionType → SessionType → SessionType
| Rec    : SessionType → SessionType
| Var    : Nat → SessionType
