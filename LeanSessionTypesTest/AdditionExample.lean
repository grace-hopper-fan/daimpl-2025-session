import LeanSessionTypesTest.Utils

open SessionType
open MsgType
open Cmd

namespace AdditionExample


-- Addition-Client: send Int1, send Int2, receive sum, close communication
def additionClient {A: ApplicationState Int} : Cmd A (Send INT (Send INT (Recv INT Eps))) :=
  SEND (fun applicationState => (applicationState, toMsgTypeInt applicationState.values["valueX"]!))
    (SEND (fun applicationState => (applicationState, toMsgTypeInt applicationState.values["valueY"]!))
      (RECV (fun msg applicationState =>
        let applicationState := {applicationState with values := applicationState.values.insert "sum" (denoteMsgType msg)}
        (applicationState))
      CLOSE))

-- Addition-Server: receive Int1, receive Int2, send sum, close communication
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


-- Initial application state for addition client
-- Maybe we could use some sort of polymorphism here and inherit from the default app state?
private def appStateClient : ApplicationState Int := mkApplicationState Int [
  ("valueX", 5),
  ("valueY", 10),
]


#eval Utils.runBothParallel (additionServer (A := Utils.appStateDefault)) (additionClient (A := appStateClient))

end AdditionExample
