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


def runBothParallel {A : ApplicationState} {S1 : SessionType} {S2 : SessionType} (cmd1 : Cmd A S1) (cmd2 : Cmd A S2) (initialState : ApplicationState) : IO Unit := do
  IO.println "X" -- to enforce nicer output, \n does not work
  IO.println "Creating channel"
  let channel ← primAccept

  -- Starte beide Kommandos parallel
  let task1 ← IO.asTask (exec cmd1 initialState channel)
  let task2 ← IO.asTask (exec cmd2 initialState channel)

  -- Warte auf beide Tasks
  let state1 ← IO.wait task1
  let state2 ← IO.wait task2

  IO.println s!"Finished"

def appState : ApplicationState := {valueX := 23, valueY := 42, sum := 0}

#eval runBothParallel (additionServer (A := appState)) (additionClient (A := appState)) appState
