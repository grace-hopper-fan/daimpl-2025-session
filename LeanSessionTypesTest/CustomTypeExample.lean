import LeanSessionTypesTest.Utils
--import LeanSessionTypes.BasicTypes

set_option linter.unusedVariables false

open SessionType
open MsgType
open Cmd
namespace CustomTypeExample

def toMsgTypeCustomType (x : CustomType) : MsgType.customType.denoteMsgType := x

-- negation client: send Int, receive -x, close
def customClient : Cmd (CustomType) 0 (Send MsgType.customType (Recv MsgType.customType eps0)) :=
  SEND (fun applicationState => (applicationState, toMsgTypeCustomType applicationState))
    (RECV (fun msg applicationState =>
      let applicationState := msg
      (applicationState))
    CLOSE)  -- Empfange die Antwort und gebe sie aus


-- negation server: receive Int, send -x, close
def customServer : Cmd (CustomType) 0 (Recv MsgType.customType (Send MsgType.customType eps0)) :=
  RECV (fun msg applicationState =>
    let applicationState := msg
    applicationState
  )
  (SEND (fun applicationState =>
    (applicationState, toMsgTypeCustomType applicationState))
  CLOSE)

def appStateCustomTypeClient : CustomType := {a := 5, b := false, c := "hello"}

def appStateCustomTypeServer : CustomType := {a := 0, b := true, c := "world"}

end CustomTypeExample
