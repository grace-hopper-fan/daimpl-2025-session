import LeanSessionTypesTest.Utils

open SessionType
open MsgType
open Cmd

namespace AdditionExample

def toMsgTypeInt (x : Int) : MsgType.int.denoteMsgType := x

-- Addition-Client: send Int1, send Int2, receive sum, close communication
def additionClient : Cmd (List Int) (Send MsgType.int (Send MsgType.int (Recv MsgType.int Eps))) :=
  SEND (fun applicationState => (applicationState, toMsgTypeInt applicationState.head!))
    (SEND (fun applicationState => (applicationState, toMsgTypeInt (applicationState.tail!.head!)))
      (RECV (fun msg applicationState =>
        let applicationState := msg :: applicationState
        (applicationState))
      CLOSE))

-- Addition-Server: receive Int1, receive Int2, send sum, close communication
def additionServer : Cmd (List Int) (Recv MsgType.int (Recv MsgType.int (Send MsgType.int Eps))) :=
  RECV (fun msg applicationState =>
          let applicationState := msg :: applicationState
          (applicationState))
    (RECV (fun msg applicationState =>
          let applicationState := msg :: applicationState
          (applicationState))
      (SEND (fun applicationState =>
              let x := applicationState.head!
              let y := applicationState.tail!.head!
              let sum := x + y
              (applicationState, toMsgTypeInt sum))
        CLOSE))

def appStateAdditionClient : List Int := [5, 2]

def appStateAdditionServer : List Int := []

end AdditionExample
