import LeanSessionTypesTest.Utils

open SessionType
open MsgType
open Cmd
namespace NegationExample

-- negation client: send Int, receive -x, close
def negationClient {A: ApplicationState Int} : Cmd A (Send INT (Recv INT Eps)) :=
  SEND (fun applicationState => (applicationState, toMsgTypeInt applicationState.values["valueX"]!))
    (RECV (fun msg applicationState =>
            let applicationState := { applicationState with values := applicationState.values.insert "valueX" (denoteMsgType msg) }
            (applicationState))
      CLOSE)  -- Empfange die Antwort und gebe sie aus




-- negation server: receive Int, send -x, close
def negationServer {A: ApplicationState Int} : Cmd A (Recv INT (Send INT Eps)) :=
  RECV (fun msg applicationState =>
          let applicationState := { applicationState with values := applicationState.values.insert "valueX" (denoteMsgType msg) }
          (applicationState))
    (SEND (fun applicationState =>
            let x := applicationState.values["valueX"]!
            let negated := -x
            (applicationState, toMsgTypeInt negated))
      CLOSE)  -- Empfange ein Int, sende negierten Wert, dann schließe die Session




private def appStateClient : ApplicationState Int :=  mkApplicationState Int [
  ("valueX", 5),
]


#eval Utils.runBothParallel (negationServer (A := Utils.appStateDefault)) (negationClient (A := appStateClient)) -- sollte -5 senden und dann die Session schließen

end NegationExample
