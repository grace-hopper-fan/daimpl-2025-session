import LeanSessionTypes.BasicTypes
import LeanSessionTypes.ChannelAPI
import LeanSessionTypes.Interpreter

open SessionType
open MsgType
open Cmd


-- Addition-Client: sende Int1, sende Int2, empfange Summe, schließe
def additionClient {A: ApplicationState Int} : Cmd A (Send INT (Send INT (Recv INT Eps))) :=
  SEND (fun applicationState => (applicationState, toMsgTypeInt applicationState.values["valueX"]!))
    (SEND (fun applicationState => (applicationState, toMsgTypeInt applicationState.values["valueY"]!))
      (RECV (fun msg applicationState =>
        let applicationState := {applicationState with values := applicationState.values.insert "sum" (denoteMsgType msg)}
        (applicationState))
      CLOSE))

-- Addition-Server: empfange Int1, empfange Int2, sende Summe, schließe
def additionServer {A: ApplicationState Int} : Cmd A (Recv INT (Recv INT (Send INT Eps))) :=
  RECV (fun msg applicationState =>
          let applicationState := {applicationState with values := applicationState.values.insert "valueX" (denoteMsgType msg)}
          (applicationState))
    (RECV (fun msg applicationState =>
          let applicationState := {applicationState with values := applicationState.values.insert "valueY" (denoteMsgType msg)}
          (applicationState))
      (SEND (fun applicationState =>
              let x := applicationState.values["valueX"]!
              let y := applicationState.values["valueY"]!
              let sum := x + y
              (applicationState, toMsgTypeInt sum))
        CLOSE))


def appStateClient : ApplicationState Int := mkApplicationState Int [
  ("valueX", 5),
  ("valueY", 10),
  ("sum", 0)
]

def appStateServer : ApplicationState Int := mkApplicationState Int [
  ("valueX", 0),
  ("valueY", 0),
  ("sum", 0)
]

def runBothParallel {A1 : ApplicationState Int} {A2 : ApplicationState Int} {S1 : SessionType} {S2 : SessionType} (cmd1 : Cmd A1 S1) (cmd2 : Cmd A2 S2) : IO Unit := do
  IO.println "X" -- to enforce nicer output, \n does not work
  IO.println "Creating channel"
  let channel ← primAccept

  -- Starte beide Kommandos parallel
  let task1 ← IO.asTask (exec cmd1 appStateServer channel)
  let task2 ← IO.asTask (exec cmd2 appStateClient channel)

  -- Warte auf beide Tasks
  _ ← IO.wait task1
  _ ← IO.wait task2

  IO.println s!"Finished"


#eval runBothParallel (additionServer (A := appStateServer)) (additionClient (A := appStateClient))
