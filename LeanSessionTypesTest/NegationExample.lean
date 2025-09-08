import LeanSessionTypesTest.Utils
--import LeanSessionTypes.BasicTypes

set_option linter.unusedVariables false

open SessionType
open MsgType
open Cmd
namespace NegationExample

def toMsgTypeInt (x : Int) : MsgType.int.denoteMsgType := x

-- negation client: send Int, receive -x, close
def negationClient : Cmd (Int) (Send MsgType.int (Recv MsgType.int Eps)) :=
  SEND (fun applicationState => (applicationState, toMsgTypeInt applicationState))
    (RECV (fun msg applicationState =>
      let applicationState := msg
      (applicationState))
    CLOSE)  -- Empfange die Antwort und gebe sie aus


-- negation server: receive Int, send -x, close
def negationServer : Cmd (Int) (Recv MsgType.int (Send MsgType.int Eps)) :=
  RECV (fun msg applicationState =>
    let applicationState := msg
    applicationState
  )
  (SEND (fun applicationState =>
    let x := applicationState
    let negated := -x
    (applicationState, toMsgTypeInt negated))
  CLOSE)


def appStateNegationClient : Int := 5
def appStateNegationServer : Int := 0


-- negation client: send Int, receive -x, close
def negationClientForLists : Cmd (MyStruct) (Send MsgType.int (Recv MsgType.int Eps)) :=
  SEND (fun applicationState => (applicationState, applicationState.intSection.head!))
    (RECV (fun msg applicationState =>
      let applicationState.intSection := msg :: applicationState.intSection
      (applicationState))
    CLOSE)  -- Empfange die Antwort und gebe sie aus


-- negation server: receive Int, send -x, close
def negationServerForLists : Cmd (MyStruct) (Recv MsgType.int (Send MsgType.int Eps)) :=
  RECV (fun msg applicationState =>
    let applicationState.intSection := msg :: applicationState.intSection
    (applicationState)
  )
  (SEND (fun applicationState =>
    let x := applicationState.intSection.head!
    let negated := -x
    (applicationState, toMsgTypeInt negated))
  CLOSE)

end NegationExample
