-- Tests für konkrete Protokolle

import LeanSessionTypes.BasicTypes
import LeanSessionTypes.Duality
import LeanSessionTypes.Examples


--Server bietet an, zu beenden oder eine Nachricht zu empfangen und dann weiterzumachen
def printServerType : Type :=
  Rec (Offer Eps (Recv String (Var Z)))


-- Client kann entweder beenden oder eine Nachricht schicken und dann weitermachen
def printClientType : Type :=
  Rec (Choice Eps (Send String (Var Z)))


-- Beweis, dass die Typen dual sind
example : Dual printServerType printClientType := by
  unfold printServerType printClientType
  infer_instance


example : Dual (Rec (Offer Eps (Recv String (Var Z)))) (Rec (Choice Eps (Send String (Var Z)))) := by infer_instance
