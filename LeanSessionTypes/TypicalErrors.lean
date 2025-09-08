import LeanSessionTypesTest.Utils

open SessionType
open MsgType
open Cmd

/- Applicationstates for the examples -/

def appStateClient : List Int := [5, 2]
def appStateServer : List Int := []

/----------------------------
  SessionTypes are not dual
----------------------------/
def notDualClient : Cmd (List Int) (Send MsgType.int (Send MsgType.int (Recv MsgType.int Eps))) :=
  SEND (fun applicationState => (applicationState, toMsgTypeInt applicationState.head!))
    (SEND (fun applicationState => (applicationState, toMsgTypeInt (applicationState.tail!.head!)))
      (RECV (fun msg applicationState =>
        let applicationState := msg :: applicationState
        (applicationState))
      CLOSE))

def notDualServer : Cmd (List Int) (Recv MsgType.int (Recv MsgType.int (Recv MsgType.int Eps))) :=
  RECV (fun msg applicationState =>
          let applicationState := msg :: applicationState
          (applicationState))
    (RECV (fun msg applicationState =>
          let applicationState := msg :: applicationState
          (applicationState))
      (RECV (fun msg applicationState =>
        let applicationState := msg :: applicationState
        (applicationState))
        CLOSE))

/- Type mismatch between Server and Client -/

/- Defined Type of the SessionType does not fit to its implementation -/
