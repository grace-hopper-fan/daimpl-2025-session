import LeanSessionTypes.BasicTypes
import LeanSessionTypes.Duality


/-!
  Wir definieren ein Protokoll, bei dem zuerst ein `Int` gesendet und dann ein `Bool` empfangen wird.
-/

def simpleSession : Type := Send Int (Recv Bool Eps)  -- Session Type: Sende ein Int, empfange ein Bool, dann beende die Session

def dualSession : Type := Recv Int (Send Bool Eps)  -- Duales Protokoll: Empfange ein Int, sende ein Bool, dann beende die Session


example : Dual (Recv Nat (Send Bool Eps)) (Send Nat (Recv Bool Eps)) := by infer_instance


def session1 : Type := Send Int (Recv Bool Eps)
def session2 : Type := Recv Int (Send Bool Eps)

-- Automatische Typenauflösung für Dual
-- instance dual_unfold {r s : Type} [Dual r s] : Dual r s := ⟨⟩

example : Dual session1 session2 := by
  unfold session1 session2  -- Explizit auflösen der Definitionen
  infer_instance            -- Jetzt findet Lean die Instanz


instance : Dual session1 session2 := dual_send
example : Dual session1 session2 := by infer_instance
example : Dual (Send Int (Recv Bool Eps)) (Recv Int (Send Bool Eps)) := by infer_instance
