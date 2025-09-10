import LeanSessionTypesTest.Utils

open SessionType
open Cmd
namespace CustomTypeExample

/--
Example client program using a custom type.

It sends a `CustomType` value, then receives a `CustomType` value, and finally closes the communication.
-/
def customClient : Cmd (CustomType) 0 (Send MsgType.customType (Recv MsgType.customType eps0)) :=
  SEND (fun applicationState => (applicationState, applicationState))
    (RECV (fun msg applicationState =>
      ({applicationState with a := msg.a}))
    CLOSE)


/--
Example server program using a custom type.

It receives a `CustomType` value, modifies it, and sends it back.
-/
def customServer : Cmd (CustomType) 0 (Recv MsgType.customType (Send MsgType.customType eps0)) :=
  RECV (fun msg applicationState =>
    ({applicationState with a := 3 * msg.a}))
  (SEND (fun applicationState =>
    (applicationState, applicationState))
  CLOSE)


/--
Exemplary application state for the custom client.

This state uses `CustomType` to hold the data to be sent.
-/
def appStateCustomTypeClient : CustomType := {a := 5, b := false, c := "hello"}


/--
Exemplary application state for the custom server.

This state uses `CustomType` to hold the data to be sent.
-/
def appStateCustomTypeServer : CustomType := {a := 0, b := true, c := "world"}


end CustomTypeExample
