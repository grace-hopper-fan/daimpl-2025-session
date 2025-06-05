-- Tests für konkrete Protokolle
/-!
import LeanSessionTypes.BasicTypes
import LeanSessionTypes.Duality
import LeanSessionTypes.Examples


--Server bietet an, zu beenden oder eine Nachricht zu empfangen und dann weiterzumachen
def printServerType : SessionType :=
  SessionType.Rec (SessionType.Offer SessionType.Eps (SessionType.Recv String (SessionType.Var 0)))


-- Client kann entweder beenden oder eine Nachricht schicken und dann weitermachen
def printClientType : SessionType :=
  SessionType.Rec (SessionType.Choice SessionType.Eps (SessionType.Send String (SessionType.Var 0)))


-- Beweis, dass die Typen dual sind
example : Dual printServerType printClientType := by
  unfold printServerType printClientType
  infer_instance


example : Dual (SessionType.Rec (SessionType.Offer SessionType.Eps (SessionType.Recv String (SessionType.Var Z)))) (SessionType.Rec (SessionType.Choice SessionType.Eps (SessionType.Send String (SessionType.Var Z)))) := by infer_instance


-/
