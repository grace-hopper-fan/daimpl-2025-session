-- Tests für Kommunikationskanäle

import Std.Sync.Channel
import LeanSessionTypes.BasicTypes
import LeanSessionTypes.Duality
import Lean.Elab.Command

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


def main : IO Unit := do
  IO.println "Starting channel test"
  -- Buffer size = 0, so it will block until the receiver is ready
  let ch  ← Std.Channel.new (some 0)
  -- Starte beide Teilnehmer als parallele Tasks
  let _ ← IO.asTask (receiver ch)
  let _ ← IO.asTask (sender2 ch)

  --pure ()


#eval main
