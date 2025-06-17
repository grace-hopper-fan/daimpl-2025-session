import Std.Sync.Channel

import LeanSessionTypes.BasicTypes
import LeanSessionTypes.ChannelAPI

open SessionType
open MsgType
open Cmd


def exec {A : Type} {S : SessionType} (cmd : Cmd A S) (applicationState : A) (channel : Channel MsgType) : IO (A) := do
  match cmd with
  | CLOSE => do
      primClose channel
      pure applicationState
  | SEND f next => do -- das next will er hier irgendwie nicht, das müsste das Cmd A S aus der Definition von SEND sein; das braucht man aber, um den Rekursionsschritt zu machen
      let (newApplicationState, message) := f applicationState -- das f ist das, was A auf A x T mappt
      primSend channel message -- der message Typ stimmt irgendwie nicht, aber in der Definition geht es nicht ohne MsgTypeDenote T und im Paper machen die das ja auch so mit dem [[ T ]]
      exec next newApplicationState channel
