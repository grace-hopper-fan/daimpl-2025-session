import Std.Sync.Channel
import LeanSessionTypes.BasicTypes

-- Parametrisierter Channel-Typ
structure OneShotChannel (S : SessionType) where
  ch : Std.Channel Nat -- Platzhalter, passe den Typ ggf. an


/--
  Sendet eine Nachricht über einen OneShotChannel mit SessionType.Send.

  Parameter:
  - `T : MsgType`
    Der Nachrichtentyp, der an dieser Stelle im Protokoll gesendet werden soll (z.B. MsgType.Nat).
  - `S : SessionType`
    Der verbleibende SessionType nach dem Senden (also das "Restprotokoll").
  - `os : OneShotChannel (SessionType.Send T S)`
    Der aktuelle OneShotChannel, der sich im Zustand "bereit zum Senden eines Werts vom Typ T" befindet.
  - `msg : Nat`
    Die zu sendende Nachricht. (Aktuell auf Nat beschränkt, da der Channel-Typ noch nicht generisch ist.)

  Rückgabewert:
  - `IO (OneShotChannel S)`
    Ein neuer OneShotChannel, der denselben darunterliegenden Lean-Channel enthält, aber auf Typ-Ebene den aktualisierten SessionType S trägt.
    Dadurch ist sichergestellt, dass der Channel nur entsprechend des Protokolls weiterverwendet werden kann.

  Hinweis:
  Nach dem Aufruf darf der alte Channel (`os`) nicht mehr verwendet werden, sondern nur noch der neue Channel im Folgezustand.
-/
def send_via_one_shot (T : MsgType) (S : SessionType) (os : OneShotChannel (SessionType.Send T S)) (msg : Nat) : IO (OneShotChannel S) := do
  let _ ← os.ch.send msg
  -- erstelle neuen oneShotChannel mit dem verbleibenden SessionType S
  pure { ch := os.ch } -- erstellt eine neue Instanz von OneShotChannel mit dem verbleibenden SessionType S
