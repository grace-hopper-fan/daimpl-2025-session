import LeanSessionTypesTest.Utils
--import LeanSessionTypes.BasicTypes

open SessionType
open MsgType
open Cmd

namespace DivisionExample

def toMsgTypeInt (l : List Int) : MsgType.int.denoteMsgType := l.head!

def toMsgTypeFloat (l : List Float) : MsgType.float.denoteMsgType := l.head!

-- Division-Client: send Int1, send Int2, receive Division result, close communication
def divisionClient : Cmd (MyStruct) 0 (Send MsgType.int (Send MsgType.int (Recv MsgType.float eps0))) :=
  SEND (fun applicationState =>
          (applicationState, applicationState.intSection.head!))
    (SEND (fun applicationState =>
            (applicationState, applicationState.intSection.tail!.head!))
      (RECV (fun msg applicationState =>
        ({ applicationState with floatSection := msg :: applicationState.floatSection }))
      CLOSE))

-- Division-Server: receive Int1, receive Int2, send Division result, close communication
def divisionServer : Cmd (MyStruct) 0 (Recv MsgType.int (Recv MsgType.int (Send MsgType.float eps0))) :=
  RECV (fun msg applicationState =>
          ({ applicationState with intSection := msg :: applicationState.intSection }))
    (RECV (fun msg applicationState =>
          ({ applicationState with intSection := msg :: applicationState.intSection }))
      (SEND (fun applicationState =>
              let x := applicationState.intSection.head!
              let y := applicationState.intSection.tail!.head!
              let sum : Float := Float.ofInt x / Float.ofInt y
              (applicationState, sum))
        CLOSE))

end DivisionExample
