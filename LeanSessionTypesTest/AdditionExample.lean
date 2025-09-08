import LeanSessionTypesTest.Utils
--import LeanSessionTypes.BasicTypes

open SessionType
open MsgType
open Cmd

namespace AdditionExample

def toMsgTypeInt (x : Int) : MsgType.int.denoteMsgType := x

-- Addition-Client: send Int1, send Int2, receive sum, close communication
def additionClient : Cmd (MyStruct) 0 (Send MsgType.int (Send MsgType.int (Recv MsgType.int eps0))) :=
  SEND (fun applicationState => (applicationState, applicationState.intSection.head!))
    (SEND (fun applicationState => (applicationState, toMsgTypeInt (applicationState.intSection.tail!.head!)))
      (RECV (fun msg applicationState =>
        let applicationState.intSection := msg :: applicationState.intSection
        ({ applicationState with intSection := msg :: applicationState.intSection }))
      CLOSE))

-- Addition-Server: receive Int1, receive Int2, send sum, close communication
def additionServer : Cmd (MyStruct) 0 (Recv MsgType.int (Recv MsgType.int (Send MsgType.int eps0))) :=
  RECV (fun msg applicationState =>
          --let applicationState.intSection := msg :: applicationState.intSection
          ({ applicationState with intSection := msg :: applicationState.intSection }))
    (RECV (fun msg applicationState =>
          --let applicationState.intSection := msg :: applicationState.intSection
          ({ applicationState with intSection := msg :: applicationState.intSection }))
      (SEND (fun applicationState =>
              let x := applicationState.intSection.head!
              let y := applicationState.intSection.tail!.head!
              let sum := x + y
              (applicationState, toMsgTypeInt sum))
        CLOSE))

def appStateAdditionClient : MyStruct := { intSection := [21, 21], floatSection := [] }

def appStateAdditionServer : MyStruct := { intSection := [], floatSection := [] }

end AdditionExample
