import LeanSessionTypesTest.Utils

open SessionType
open Cmd

namespace AdditionExample

/--
Addition client program.

This example sends an `Int` value, then another `Int` value, then receives an `Int` value, and finally closes the communication.
-/
def additionClient : Cmd (MyStruct) 0 (Send MsgType.int (Send MsgType.int (Recv MsgType.int eps0))) :=
  SEND (fun applicationState => (applicationState, applicationState.intSection.head!))
    (SEND (fun applicationState => (applicationState, (applicationState.intSection.tail!.head!)))
      (RECV (fun msg applicationState =>
        let applicationState.intSection := msg :: applicationState.intSection
        ({ applicationState with intSection := msg :: applicationState.intSection }))
      CLOSE))


/--
Addition server program.

This example receives two `Int` values, adds them, and sends the resulting `Int` value back.
-/
def additionServer : Cmd (MyStruct) 0 (Recv MsgType.int (Recv MsgType.int (Send MsgType.int eps0))) :=
  RECV (fun msg applicationState =>
    ({ applicationState with intSection := msg :: applicationState.intSection }))
    (RECV (fun msg applicationState =>
      ({ applicationState with intSection := msg :: applicationState.intSection }))
      (SEND (fun applicationState =>
        let x := applicationState.intSection.head!
        let y := applicationState.intSection.tail!.head!
        let sum := x + y
        (applicationState, sum))
        CLOSE))


/--
Exemplary application state for the addition client.

This state uses `intSection` of the `MyStruct` to hold the integers to be added.
-/
def appStateAdditionClient : MyStruct := { intSection := [21, 21], floatSection := [] }


/--
Exemplary application state for the addition server.

This state uses `intSection` of the `MyStruct` to temporarily store the integers to be added.
-/
def appStateAdditionServer : MyStruct := { intSection := [], floatSection := [] }


end AdditionExample
