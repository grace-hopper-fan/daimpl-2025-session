import LeanSessionTypesTest.Utils

open SessionType
open Cmd

namespace DivisionExample

/--
Example of a division client program.

The client sends two `Int` values, and receives a `Float` value as the result.
-/
def divisionClient : Cmd (MyStruct) (Send MsgType.int (Send MsgType.int (Recv MsgType.float Eps))) :=
  SEND (
    fun applicationState =>
      (applicationState, applicationState.intSection.head!))
    (SEND (
      fun applicationState =>
        (applicationState, applicationState.intSection.tail!.head!))
      (RECV (
        fun msg applicationState =>
          ({ applicationState with floatSection := msg :: applicationState.floatSection }))
      CLOSE))


/--
Example of a division server program.

It receives two `Int` values, divides them, and sends the resulting `Float` value back.
-/
def divisionServer : Cmd (MyStruct) (Recv MsgType.int (Recv MsgType.int (Send MsgType.float Eps))) :=
  RECV (
    fun msg applicationState =>
      ({ applicationState with intSection := msg :: applicationState.intSection }))
    (RECV (
      fun msg applicationState =>
        ({ applicationState with intSection := msg :: applicationState.intSection }))
      (SEND (
        fun applicationState =>
          let x := applicationState.intSection.head!
          let y := applicationState.intSection.tail!.head!
          let sum : Float := Float.ofInt x / Float.ofInt y
          (applicationState, sum)
        )
      CLOSE))


end DivisionExample
