import LeanSessionTypesTest.Utils

open SessionType
open Cmd
namespace NegationExample

-- das musste als Workaround her, er sonst nicht erkannt hat, dass Eps ein SessionType 0 ist
-- das hier funktioniert nicht und wir wissen auch nicht, wie wir LEAN sonst sagen können, dass Eps ein SessionType 0 ist
-- def negationClient : Cmd Int 0 (Send MsgType.int (Recv MsgType.int (Eps))) :=
--def eps0 : SessionType 0 := Eps


/---
Example of a client that sends an integer and receives its negation.
-/
def negationClient : Cmd Int 0 (Send MsgType.int (Recv MsgType.int (eps0))) :=
  SEND (fun applicationState => (applicationState, toMsgTypeInt applicationState))
    (RECV (fun msg applicationState =>
      let applicationState := msg
      (applicationState))
    CLOSE)  -- Empfange die Antwort und gebe sie aus


/--
Example of a server that receives an integer and sends back its negation.
-/
def negationServer : Cmd (Int) 0 (Recv MsgType.int (Send MsgType.int (eps0))) :=
  RECV (fun msg _ =>
    let applicationState := msg
    applicationState
  )
  (SEND (fun applicationState =>
    let x := applicationState
    let negated := -x
    (applicationState, negated))
  CLOSE)


/--
Application state for the negation client.

It only contains the integer to be negated.
-/
def appStateNegationClient : Int := 5


/--
Application state for the negation server.
It temporarily stores the integer to be negated.
-/
def appStateNegationServer : Int := 0


/-
  Versions for usage with lists, e.g., used in the branching examples.
-/

/--
Example of a client that negates a list of integers.

It sends an `Int` value, then receives the negated `Int` value, and finally closes the communication.
The difference to `negationClient` is that it uses a list structure to hold the value.
-/
def negationClientForLists : Cmd (MyStruct) 0 (Send MsgType.int (Recv MsgType.int (eps0))) :=
  SEND (fun applicationState => (applicationState, applicationState.intSection.head!))
    (RECV (fun msg applicationState =>
      let _ := msg :: applicationState.intSection
      (applicationState))
    CLOSE)


/--
Example of a server that negates a list of integers.

It receives an `Int` value, then sends back the negated `Int` value, and finally closes the communication.
The difference to `negationServer` is that it uses a list structure to temporarily hold the value.
-/
def negationServerForLists : Cmd (MyStruct) 0 (Recv MsgType.int (Send MsgType.int (eps0))) :=
  RECV (fun msg applicationState =>
    let _ := msg :: applicationState.intSection
    (applicationState)
  )
  (SEND (fun applicationState =>
    let x := applicationState.intSection.head!
    let negated := -x
    (applicationState, negated))
  CLOSE)


end NegationExample
