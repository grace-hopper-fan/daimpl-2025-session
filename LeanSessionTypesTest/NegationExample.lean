import LeanSessionTypesTest.Utils

open SessionType
open Cmd
namespace NegationExample

/---
Example of a client that sends an integer and receives its negation.
-/
def negationClient : Cmd (Int) (Send MsgType.int (Recv MsgType.int Eps)) :=
  SEND (fun applicationState => (applicationState, applicationState))
    (RECV (fun msg _ =>
      let applicationState := msg
      (applicationState))
    CLOSE)  -- Empfange die Antwort und gebe sie aus


/--
Example of a server that receives an integer and sends back its negation.
-/
def negationServer : Cmd (Int) (Recv MsgType.int (Send MsgType.int Eps)) :=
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


/--
Example of a client that negates a list of integers.

It sends an `Int` value, then receives the negated `Int` value, and finally closes the communication.
The difference to `negationClient` is that it uses a list structure to hold the value.
-/
def negationClientForLists : Cmd (MyStruct) (Send MsgType.int (Recv MsgType.int Eps)) :=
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
def negationServerForLists : Cmd (MyStruct) (Recv MsgType.int (Send MsgType.int Eps)) :=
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
