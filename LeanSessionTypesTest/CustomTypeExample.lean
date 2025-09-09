import LeanSessionTypesTest.Utils

open SessionType
open Cmd
namespace CustomTypeExample

def customClient : Cmd (CustomType) (Send MsgType.customType (Recv MsgType.customType Eps)) :=
  SEND (fun applicationState => (applicationState, applicationState))
    (RECV (fun msg applicationState =>
      ({applicationState with a := msg.a}))
    CLOSE)  -- Empfange die Antwort und gebe sie aus

def customServer : Cmd (CustomType) (Recv MsgType.customType (Send MsgType.customType Eps)) :=
  RECV (fun msg applicationState =>
    ({applicationState with a := 3 * msg.a}))
  (SEND (fun applicationState =>
    (applicationState, applicationState))
  CLOSE)

def appStateCustomTypeClient : CustomType := {a := 5, b := false, c := "hello"}

def appStateCustomTypeServer : CustomType := {a := 0, b := true, c := "world"}

end CustomTypeExample
