import LeanSessionTypes.BasicTypes
import LeanSessionTypes.ChannelAPI
import LeanSessionTypes.Interpreter

open SessionType
open MsgType
open Cmd

namespace Utils

def appStateDefault : ApplicationState Int := mkApplicationState Int [

]


def runBothParallel {A1 : ApplicationState Int} {A2 : ApplicationState Int} {S1 : SessionType} {S2 : SessionType} (cmd1 : Cmd A1 S1) (cmd2 : Cmd A2 S2) : IO Unit := do
  IO.println "X"
  IO.println "Creating channel"
  let channel ← primAccept

  let task1 ← IO.asTask (exec cmd1 A1 channel)
  let task2 ← IO.asTask (exec cmd2 A2 channel)

  _ ← IO.wait task1
  _ ← IO.wait task2

  IO.println s!"Finished"

end Utils
