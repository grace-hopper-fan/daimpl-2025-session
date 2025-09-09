import LeanSessionTypes.Recursion.RecursionDefinitions
import LeanSessionTypesTest.Utils
import LeanSessionTypes.Interpreter

open SessionType
open MsgType
open Cmd

def eps1 : SessionType 1 := SessionType.Eps -- benötigt, siehe Kommentar Z. 14 im NegationExample
def eps2 : SessionType 2 := SessionType.Eps -- benötigt, siehe Kommentar Z. 14 im NegationExample


def dummySessionType0 : SessionType 0 := Send MsgType.int (Recv MsgType.int eps0)
def dummySessionType1 : SessionType 1 := Send MsgType.int (Recv MsgType.int eps1)
def dummySessionType2 : SessionType 2 := Send MsgType.int (Recv MsgType.int eps2)



def dummyCommand0 : Cmd Int 0 dummySessionType0 :=
  SEND (fun applicationState => (applicationState, toMsgTypeInt applicationState))
    (RECV (fun msg applicationState =>
      let applicationState := msg
      (applicationState))
    CLOSE)


def dummyCommand1 : Cmd Int 1 dummySessionType1 :=
    SEND (fun applicationState => (applicationState, toMsgTypeInt applicationState))
      (RECV (fun msg applicationState =>
        let applicationState := msg
        (applicationState))
      CLOSE)

def dummyCommand2 : Cmd Int 2 dummySessionType2 :=
    SEND (fun applicationState => (applicationState, toMsgTypeInt applicationState))
      (RECV (fun msg applicationState =>
        let applicationState := msg
        (applicationState))
      CLOSE)



def stackTester (stack : CmdStack 0 Int) (dC0 : Cmd Int 0 dummySessionType0) (dC1 : Cmd Int 1 dummySessionType1) (dC2 : Cmd Int 2 dummySessionType2) : IO Unit :=
  let pushedStack1 := push stack dC0
  dbg_trace s!"Stack after push: \n" ++ printCmdStack pushedStack1 -- pushedStack1 ist vom Typ CmdStack 1 Int

  let pushedStack2 := push pushedStack1 dC1
  dbg_trace s!"Stack after push: \n" ++ printCmdStack pushedStack2 -- pushedStack2 ist vom Typ CmdStack 2 Int
  let pushedStack3 := push pushedStack2 dC2
  dbg_trace s!"Stack after push: \n" ++ printCmdStack pushedStack3 -- pushedStack3 ist vom Typ CmdStack 3 Int
  dbg_trace s!"-- Finished pushing --"

  let popCount : Fin 3 := 1
  let poppedStack1 := pop pushedStack3 popCount
  dbg_trace s!"Stack after pop: \n" ++ printCmdStack poppedStack1 -- poppedStack1 ist vom Typ CmdStack 2 Int

  let popCount2 : Fin 2 := 1
  let poppedStack2 := pop poppedStack1 popCount2
  dbg_trace s!"Stack after pop: \n" ++ printCmdStack poppedStack2 -- poppedStack2 ist vom Typ CmdStack 1 Int

  let poppedStack3 :=
    if n == toN (Nat.succ k) then
      emptyCmdStack
    else
      let popCount3 : Fin 1 := 1
      pop poppedStack2 popCount3
  dbg_trace s!"Stack after pop: \n" ++ printCmdStack poppedStack3 -- poppedStack3 ist vom Typ CmdStack 0 Int



  pure ()

#eval stackTester defaultCmdStack dummyCommand0 dummyCommand1 dummyCommand2
