-- Tests für Kommunikationskanäle

import Std.Sync.Channel

import LeanSessionTypes.BasicTypes
import LeanSessionTypes.Duality
--import LeanSessionTypes.OneShotChannel

open SessionType
open MsgType

-- def openChannel : IO Unit := do
--   let c: Std.Channel Nat ← Std.Channel.new
--   let kk <- c.send 33
--   IO.println "Channel created"

-- def sendOtherChannel (c : Std.Channel Nat) :=
--     c.send 42

-- def openChannelOfType (α : Type) : IO (Std.Channel α) :=
--   Std.Channel.new

-- def dual : Session → Session → Prop := sorry -- sorry is an incomplete placeholder

-- can be used in a function: let ch : Channel String ← Channel.new

-- Experiment --

def sender (ch : Std.Channel String) : IO Unit := do
  _ ← ch.send "Hello, test"
  IO.println "Sent message"
  pure ()

/-- Send message via channel without side effects -/
def sender2 (ch : Std.Channel String) : BaseIO (Task Unit) :=
  ch.send "hello test 2"

/-- Receive message from channel -/
def receiver (ch : Std.Channel String) : IO Unit := do
  let task ← ch.recv
  let msg ← IO.wait task
  IO.println s!"Received message: {msg}"


def channelTest : IO Unit := do
  IO.println "X"
  IO.println "Starting channel test"
  -- Buffer size = 0, so it will block until the receiver is ready
  let ch  ← Std.Channel.new (some 0)
  -- Starte beide Teilnehmer als parallele Tasks
  let _ ← IO.asTask (receiver ch)
  let _ ← IO.asTask (sender2 ch)

-- Test discontinued
/-def oneShotChannelTest : IO Unit := do
  IO.println "X"
  IO.println "Starting  test"
  let ch  ← Std.CloseableChannel.new (some 0)
  let first_OsCh_sender : OneShotChannel ChanMsg (Send Int (Send Int Eps)) := { ch := ch }
  let first_OsCh_receiver : OneShotChannel ChanMsg (Recv Int (Recv Int Eps)) := { ch := ch }


  -- Sende eine Nachricht über den OneShotChannel
  let second_OsCh_sender ← sendViaOneShot Int (Send Int Eps) first_OsCh_sender 42
  let second_OsCh_sender ← sendViaOneShot Int (Send Int Eps) first_OsCh_sender 42
  IO.println s!"Sent message via OneShotChannel: 42"

  let third_OsCh_sender ← sendViaOneShot Int Eps second_OsCh_sender 43
  IO.println s!"Sent another message via OneShotChannel: 43"

  --let third_OsCh_sender ← sendViaOneShot MsgType.Int SessionType.Eps first_OsCh_sender 43
  --IO.println s!"Sent another message via OneShotChannel: 43"

  let (firstMessage, second_OsCh_receiver) ← recvViaOneShot Int (Recv Int Eps) first_OsCh_receiver
  IO.println s!"Received message via OneShotChannel: {firstMessage}"

  let (secondMessage, third_OsCh_receiver) ← recvViaOneShot Int Eps second_OsCh_receiver
  IO.println s!"Received another message via OneShotChannel: {secondMessage}"

#eval oneShotChannelTest-/
