import LeanSessionTypes.BasicTypes
import LeanSessionTypes.ChannelAPI
import LeanSessionTypes.Interpreter

open SessionType
open MsgType
open Cmd


/--
def runServer {A : ApplicationState Int} {S : SessionType} (cmd : Cmd A S) (initialState : ApplicationState Int) : IO (ApplicationState Int) := do
  let channel ← primAccept
  exec cmd initialState channel
  --/

-- Negation-Client: sende Int, empfange -x, schließe
def negationClient {A: ApplicationState Int} : Cmd A (Send INT (Recv INT Eps)) :=
  SEND (fun applicationState => (applicationState, toMsgTypeInt applicationState.values["valueX"]!))
    (RECV (fun msg applicationState =>
            let applicationState := { applicationState with values := applicationState.values.insert "valueX" (denoteMsgType msg) }
            (applicationState))
      CLOSE)  -- Empfange die Antwort und gebe sie aus

-- Negation-Server: empfange Int, sende -x, schließe
def negationServer {A: ApplicationState Int} : Cmd A (Recv INT (Send INT Eps)) :=
  RECV (fun msg applicationState =>
          let applicationState := { applicationState with values := applicationState.values.insert "valueX" (denoteMsgType msg) }
          (applicationState))
    (SEND (fun applicationState =>
            let x := applicationState.values["valueX"]!
            let negated := -x
            (applicationState, toMsgTypeInt negated))
      CLOSE)  -- Empfange ein Int, sende negierten Wert, dann schließe die Session

def appState : ApplicationState Int := mkApplicationState Int [
  ("valueX", 23),
  ("valueY", 42),
  ("sum", 0)
]


def runBothParallel {A : ApplicationState Int} {S1 : SessionType} {S2 : SessionType} (cmd1 : Cmd A S1) (cmd2 : Cmd A S2) (initialState : ApplicationState Int) : IO Unit := do
  IO.println "X" -- to enforce nicer output, \n does not work
  IO.println "Creating channel"
  let channel ← primAccept

  -- Starte beide Kommandos parallel
  let task1 ← IO.asTask (exec cmd1 initialState channel)
  let task2 ← IO.asTask (exec cmd2 initialState channel)

  -- Warte auf beide Tasks
  _ ← IO.wait task1
  _ ← IO.wait task2

  IO.println s!"Finished"

#eval runBothParallel (negationServer (A := appState)) (negationClient (A := appState)) appState -- sollte -23 senden und dann die Session schließen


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
