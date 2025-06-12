import Std.Sync.Channel
import LeanSessionTypes.BasicTypes

open SessionType
open MsgType

-- Parametrisierter Channel-Typ
structure OneShotChannel (PayloadType: Type) (S : SessionType) where -- (MsgType : Type) ist wichtig
  ch : Std.CloseableChannel PayloadType

-- TODO: Wird die Funktion überhaupt aufgerufen??
-- erzeugt einen neuen OneShotChannel für einen gegebenen SessionType S
-- die Funktion nimmt einen Session Type S als Parameter und gibt ein Tupel bestehend aus einem OneShotChannel und einem Std.CloseableChannel zurück
--def mkOneShotChannel (S : SessionType) : IO (OneShotChannel S × Std.CloseableChannel Nat) := do
  --let ch ← Std.CloseableChannel.new (some 0)
  --let oneShotCh : OneShotChannel S := { ch := ch }
  --pure (oneShotCh, ch)

structure ChanMsg where --(MsgType: Type) where
  value: Nat
  --next: Std.CloseableChannel ChanMsg -- der nächste Kanal, der für die Kommunikation verwendet wird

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
  Nach dem Aufruf kann im Folgezustand nur noch der neue Channel verwendet werden, da der alte Channel (`os`) geschlossen wurde.
-/
def sendViaOneShot (T : MsgType) (S : SessionType) (os : OneShotChannel ChanMsg (Send T S)) (msg : Nat) : IO (OneShotChannel ChanMsg S) := do
  -- Erzeuge neuen Channel für das Restprotokoll S
  let newInternalChannel : Std.CloseableChannel ChanMsg ← Std.CloseableChannel.new (some 0)
  -- Sende die Nachricht und den neuen Channel zusammen
  let chanMsg := ChanMsg.mk msg
  let _ ← os.ch.send chanMsg
  let _ ← os.ch.close
  let _ ← os.ch.send chanMsg
  --erstelle neuen oneShotChannel mit dem verbleibenden SessionType S
  pure { ch := os.ch } -- erstellt eine neue Instanz von OneShotChannel mit dem verbleibenden SessionType S

def recvViaOneShot (T : MsgType) (S : SessionType) (os : OneShotChannel ChanMsg (Recv T S)) : IO (Nat × OneShotChannel ChanMsg S) := do
  let task ← os.ch.recv
  let optMsg ← IO.wait task
  match optMsg with
  | some msg =>
      -- erstelle neuen oneShotChannel mit dem verbleibenden SessionType S
      pure (msg.value, { ch := os.ch }) -- gibt die empfangene Nachricht und den neuen OneShotChannel zurück
  | none =>
      throw (IO.userError "No message received on channel, channel may have been closed")
