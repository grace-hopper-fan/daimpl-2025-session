import Lean
import Lean.Elab.Tactic

/-!
  Hier werden die grundlegenden Typen und die Dualitätsrelation definiert
  TODO: Rekursion hinzufügen
-/

-- Definition der Session Types mit expliziten Konstruktoren
inductive Send (a : Type) (r : Type) : Type

inductive Recv (a : Type) (r : Type) : Type

inductive Eps : Type

inductive Choice (r s : Type) : Type

inductive Offer (r s : Type) : Type

inductive Rec (r : Type) : Type

inductive Var (v : Type) : Type

inductive Z : Type
