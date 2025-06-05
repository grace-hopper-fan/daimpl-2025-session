-- Tests für Kommunikationskanäle

import Std.Sync.Channel
import LeanSessionTypes.BasicTypes
import LeanSessionTypes.Duality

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
  _ ← ch.send "Hello, World!"
  pure ()


def receiver (ch : Std.Channel String) : IO Unit := do
  let msg ← ch.recv?
  match msg.get with
  | some s => IO.println s
  | none   => IO.println "Channel closed"


def main : IO Unit := do

  IO.println "Starte main!"
  let ch : Std.Channel String ← Std.Channel.new
  -- Starte beide Teilnehmer als parallele Tasks
  let _ ← IO.asTask (sender ch)
  let _ ← IO.asTask (receiver ch)
  --pure ()

#eval main
