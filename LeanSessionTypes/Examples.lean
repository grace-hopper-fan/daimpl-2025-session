import LeanSessionTypes.BasicTypes
import LeanSessionTypes.ChannelAPI
import LeanSessionTypes.Interpreter

open SessionType
open MsgType
open Cmd


def runServer {A : Type} {S : SessionType} (cmd : Cmd A S) (initialState : A) : IO A := do
  let channel ← primAccept
  exec cmd initialState channel

-- Negation-Client: sende Int, empfange -x, schließe
def negationClient (inputValue : Int) : Cmd Int (Send INT (Recv INT Eps)) :=
  SEND (fun state => (state, toMsgType inputValue))
       (RECV (fun msg state => MsgTypeDenote msg) CLOSE)


-- Negation-Server: empfange Int, sende -x, schließe
def negationServer : Cmd Int (Recv INT (Send INT Eps)) :=
  RECV  (fun msg applicationState => (MsgTypeDenote msg))
        (SEND (fun x =>
          let negated := -x
          (42, toMsgType negated)
        ) CLOSE)  -- Empfange ein Int, sende -x, dann schließe die Session

-- Beispiel für das Starten eines Servers:
def testNegServer : IO Int :=
  runServer negationServer 23  -- starte mit Zustand 23

def runBoth : IO (Int × Int) := do
  let channel ← primAccept

  -- Simuliere parallele Ausführung
  -- (In der Realität würden sie in separaten Threads laufen)
  let serverTask := exec negationServer 0 channel
  let clientTask := exec (negationClient 42) 0 channel

  let serverResult ← serverTask
  let clientResult ← clientTask

  IO.println s!"Server result: {serverResult}"
  IO.println s!"Client result: {clientResult}"

  pure (serverResult, clientResult)

#eval runBoth -- sollte den Server starten und 23 als Anfangswert verwenden

/-!
/-!
  Wir definieren ein Protokoll, bei dem zuerst ein `Int` gesendet und dann ein `Bool` empfangen wird.
-/

def simpleSession : SessionType := SessionType.Send Int (SessionType.Recv Bool SessionType.Eps)  -- Session Type: Sende ein Int, empfange ein Bool, dann beende die Session

def dualSession : SessionType := SessionType.Recv Int (SessionType.Send Bool SessionType.Eps)  -- Duales Protokoll: Empfange ein Int, sende ein Bool, dann beende die Session


example : Dual (SessionType.Recv Nat (SessionType.Send Bool SessionType.Eps)) (SessionType.Send Nat (SessionType.Recv Bool SessionType.Eps)) := by infer_instance


def session1 : SessionType := SessionType.Send Int (SessionType.Recv Bool SessionType.Eps)
def session2 : SessionType := SessionType.Recv Int (SessionType.Send Bool SessionType.Eps)

-- Automatische Typenauflösung für Dual
-- instance dual_unfold {r s : Type} [Dual r s] : Dual r s := ⟨⟩

example : Dual session1 session2 := by
  unfold session1 session2  -- Explizit auflösen der Definitionen
  infer_instance            -- Jetzt findet Lean die Instanz

example : Dual (SessionType.Send Int (SessionType.Recv Bool SessionType.Eps)) (SessionType.Recv Int (SessionType.Send Bool SessionType.Eps)) := by infer_instance


/-!

def mySession : SessionType := Send Int (Recv Bool Eps)
def myDual : SessionType := dual mySession

example : Dual mySession myDual := by
  unfold mySession myDual   -- Explizit auflösen der Definitionen
  infer_instance            -- Jetzt findet Lean die Instanz

-/
-/
