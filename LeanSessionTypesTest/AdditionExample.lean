import LeanSessionTypes.BasicTypes
import LeanSessionTypes.ChannelAPI
import LeanSessionTypes.Interpreter

open SessionType
open MsgType
open Cmd


-- Addition-Client: sende Int1, sende Int2, empfange Summe, schließe
def additionClient {A: ApplicationState} : Cmd A (Send INT (Send INT (Recv INT Eps))) :=
  SEND (fun applicationState => (applicationState, toMsgTypeInt applicationState.valueX))
    (SEND (fun applicationState => (applicationState, toMsgTypeInt applicationState.valueY))
      (RECV (fun msg applicationState =>
        let applicationState := { applicationState with sum := denoteMsgType msg }
        applicationState)
      CLOSE))

-- Addition-Server: empfange Int1, empfange Int2, sende Summe, schließe
def additionServer {A: ApplicationState} : Cmd A (Recv INT (Recv INT (Send INT Eps))) :=
  RECV (fun msg applicationState =>
          let applicationState := { applicationState with valueX := denoteMsgType msg }
          (applicationState))
    (RECV (fun msg applicationState =>
          let applicationState := { applicationState with valueY := denoteMsgType msg }
          (applicationState))
      (SEND (fun applicationState =>
              let x := applicationState.valueX
              let y := applicationState.valueY
              let sum := x + y
              (applicationState, toMsgTypeInt sum))
        CLOSE))


def appStateClient : ApplicationState := {valueX := 23, valueY := 42, sum := 0}
def appStateServer : ApplicationState := {valueX := 0, valueY := 0, sum := 0}

def runBothParallel {A1 : ApplicationState} {A2 : ApplicationState} {S1 : SessionType} {S2 : SessionType} (cmd1 : Cmd A1 S1) (cmd2 : Cmd A2 S2) : IO Unit := do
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
