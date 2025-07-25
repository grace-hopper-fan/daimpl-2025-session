import LeanSessionTypesTest.Utils

set_option linter.unusedVariables false

open SessionType
open MsgType
open Cmd
namespace NegationExample

-- negation client: send Int, receive -x, close
def negationClient : Cmd (Int) (Send INT (Recv INT Eps)) :=
  SEND (fun applicationState => (applicationState, toMsgTypeInt applicationState))
    (RECV (fun msg applicationState =>
      let applicationState := (denoteMsgType msg)
      (applicationState))
    CLOSE)  -- Empfange die Antwort und gebe sie aus


-- negation server: receive Int, send -x, close
def negationServer : Cmd (Int) (Recv INT (Send INT Eps)) :=
  RECV (fun msg applicationState =>
    let applicationState := (denoteMsgType msg)
    applicationState
  )
  (SEND (fun applicationState =>
    let x := applicationState
    let negated := -x
    (applicationState, toMsgTypeInt negated))
  CLOSE)


def appStateNegationClient : Int := 5
def appStateNegationServer : Int := 0

end NegationExample
