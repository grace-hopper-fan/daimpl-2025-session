import LeanSessionTypesTest.Utils

open SessionType
open MsgType
open Cmd

/- Applicationstates for the examples -/

namespace TypicalErrors

/-------------------------------------------------------------------------------------------------------
  SessionTypes are not dual
--------------------------------------------------------------------------------------------------------/
def notDualClient : Cmd (MyStruct) (Send MsgType.int (Send MsgType.int (Recv MsgType.int Eps))) :=
  SEND (fun applicationState => (applicationState, toMsgTypeInt applicationState.intSection.head!))
    (SEND (fun applicationState => (applicationState, toMsgTypeInt (applicationState.intSection.tail!.head!)))
      (RECV (fun msg applicationState =>
        ({ applicationState with intSection := msg :: applicationState.intSection }))
      CLOSE))

def notDualServer : Cmd (MyStruct) (Recv MsgType.int (Recv MsgType.int (Recv MsgType.int Eps))) :=
  RECV (fun msg applicationState =>
          ({ applicationState with intSection := msg :: applicationState.intSection }))
    (RECV (fun msg applicationState =>
          ({ applicationState with intSection := msg :: applicationState.intSection }))
      (RECV (fun msg applicationState =>
        ({ applicationState with intSection := msg :: applicationState.intSection }))
        CLOSE))

def appStateNotDualClient : MyStruct := { intSection := [21, 21], floatSection := [] }

def appStateNotDualServer : MyStruct := { intSection := [], floatSection := [] }


/- ------------------------------------------------------------------------------------------------------
  Type mismatch between Server and Client
------------------------------------------------------------------------------------------------------- -/

/- ------------------------------------------------------------------------------------------------------
  Defined Type of the SessionType does not fit to its implementation
------------------------------------------------------------------------------------------------------- -/
end TypicalErrors
