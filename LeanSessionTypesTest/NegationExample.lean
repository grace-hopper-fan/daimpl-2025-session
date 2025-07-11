import LeanSessionTypesTest.Utils

open SessionType
open MsgType
open Cmd
namespace NegationExample

-- negation client: send Int, receive -x, close
def negationClient : Cmd (ApplicationState Int) (Send INT (Recv INT Eps)) :=
  SEND (fun applicationState => (applicationState, toMsgTypeInt applicationState.values["valueX"]!))
    (RECV (fun msg applicationState =>
      let applicationState := { applicationState with values := applicationState.values.insert "valueX" (denoteMsgType msg) }
      (applicationState))
    CLOSE)  -- Empfange die Antwort und gebe sie aus


-- negation server: receive Int, send -x, close
def negationServer : Cmd (ApplicationState Int) (Recv INT (Send INT Eps)) :=
  RECV (fun msg applicationState =>
    let applicationState := { applicationState with values := applicationState.values.insert "valueX" (denoteMsgType msg) }
    applicationState
  )
  (SEND (fun applicationState =>
    let x := applicationState.values["valueX"]!
    let negated := -x
    (applicationState, toMsgTypeInt negated))
  CLOSE)

end NegationExample
