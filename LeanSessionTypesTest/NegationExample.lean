import LeanSessionTypesTest.Utils
--import LeanSessionTypes.BasicTypes

set_option linter.unusedVariables false

open SessionType
open MsgType
open Cmd
namespace NegationExample

def toMsgTypeInt (x : Int) : MsgType.int.denoteMsgType := x


-- das musste als Workaround her, er sonst nicht erkannt hat, dass Eps ein SessionType 0 ist
-- das hier funktioniert nicht und wir wissen auch nicht, wie wir LEAN sonst sagen können, dass Eps ein SessionType 0 ist
-- def negationClient : Cmd Int 0 (Send MsgType.int (Recv MsgType.int (Eps))) :=
--def eps0 : SessionType 0 := Eps


-- negation client: send Int, receive -x, close
def negationClient : Cmd Int 0 (Send MsgType.int (Recv MsgType.int (eps0))) :=
  SEND (fun applicationState => (applicationState, toMsgTypeInt applicationState))
    (RECV (fun msg applicationState =>
      let applicationState := msg
      (applicationState))
    CLOSE)  -- Empfange die Antwort und gebe sie aus


-- negation server: receive Int, send -x, close
def negationServer : Cmd (Int) 0 (Recv MsgType.int (Send MsgType.int (eps0))) :=
  RECV (fun msg applicationState =>
    let applicationState := msg
    applicationState
  )
  (SEND (fun applicationState =>
    let x := applicationState
    let negated := -x
    (applicationState, toMsgTypeInt negated))
  CLOSE)


def appStateNegationClient : Int := 5
def appStateNegationServer : Int := 0


/-
  Versions for usage with lists, e.g., used in the branching examples.
-/

-- negation client: send Int, receive -x, close
def negationClientForLists : Cmd (MyStruct) 0 (Send MsgType.int (Recv MsgType.int (eps0))) :=
  SEND (fun applicationState => (applicationState, applicationState.intSection.head!))
    (RECV (fun msg applicationState =>
      let applicationState.intSection := msg :: applicationState.intSection
      (applicationState))
    CLOSE)  -- Empfange die Antwort und gebe sie aus


-- negation server: receive Int, send -x, close
def negationServerForLists : Cmd (MyStruct) 0 (Recv MsgType.int (Send MsgType.int (eps0))) :=
  RECV (fun msg applicationState =>
    let applicationState.intSection := msg :: applicationState.intSection
    (applicationState)
  )
  (SEND (fun applicationState =>
    let x := applicationState.intSection.head!
    let negated := -x
    (applicationState, toMsgTypeInt negated))
  CLOSE)

end NegationExample
