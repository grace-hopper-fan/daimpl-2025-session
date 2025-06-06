-- Tests für Kommunikationskanäle

import Std.Sync.Channel

import LeanSessionTypes.BasicTypes
import LeanSessionTypes.Duality
import LeanSessionTypes.OneShotChannel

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


def oneShotChannelTest : IO Unit := do
  IO.println "X"
  IO.println "Starting OneShotChannel test"
  let ch  ← Std.CloseableChannel.new (some 0)
  let first_OsCh_sender : OneShotChannel (SessionType.Send MsgType.Int SessionType.Eps) := { ch := ch }
  let first_OsCh_receiver : OneShotChannel (SessionType.Recv MsgType.Int SessionType.Eps) := { ch := ch }

  -- Sende eine Nachricht über den OneShotChannel
  let second_OsCh_sender ← sendViaOneShot MsgType.Int SessionType.Eps first_OsCh_sender 42
  IO.println s!"Sent message via OneShotChannel: 42"
  --let third_OsCh_sender ← sendViaOneShot MsgType.Int SessionType.Eps first_OsCh_sender 43
  --IO.println s!"Sent another message via OneShotChannel: 43"
  let (firstMessage, second_OsCh_receiver) ← recvViaOneShot MsgType.Int SessionType.Eps first_OsCh_receiver
  IO.println s!"Received message via OneShotChannel: {firstMessage}"

  --let secondTry ← sendViaOneShot MsgType.Int SessionType.Eps osCh 43

  -- Empfange die Nachricht
  --let (firstMessage, recvCh) ← recvViaOneShot MsgType.Int SessionType.Eps newOsCh
  --let task ← newOsCh.ch.recv
  --let msg ← IO.wait task
  --let task2 ← newOsCh.ch.recv
  --let msg2 ← IO.wait task2
  --IO.println s!"Received message from OneShotChannel: {msg}"
  --IO.println s!"Received message from second OneShotChannel: {msg2}"

  -- Try to send another message with the old channel (should not work)
  -- This fails currently, but I am not sure if I am using this correctly or if it even should work

  -- let task2 ← sendViaOneShot MsgType.Int SessionType.Eps osCh 43
  -- let msg2 ← IO.wait task2
  -- IO.println s!"Received message from old OneShotChannel: {msg2}"

--#eval channelTest
#eval oneShotChannelTest
