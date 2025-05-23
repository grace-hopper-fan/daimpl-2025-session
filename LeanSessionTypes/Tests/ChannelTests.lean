-- Tests für Kommunikationskanäle

import Std.Sync.Channel
import LeanSessionTypes.BasicTypes
import LeanSessionTypes.Duality

/-!
    1. Wie öffnet man einen Channel?
-/

def openChannel : IO Unit := do
  let c: Std.Channel Nat ← Std.Channel.new
  let kk <- c.send 33

  IO.println "Channel created"



def sendOtherChannel (c : Std.Channel Nat) :=
    c.send 42

def openChannelOfType (α : Type) : IO (Std.Channel α) :=
  Std.Channel.new α

-- Meeting Help: --

def dual:Session -> Session -> Prop

let ch : Channel String ← Channel.new


-- Experiment --

def sender (ch : Channel String) : IO Unit := do
  _ ← ch.send "Hello, World!"
  pure ()

def receiver (ch : Std.Channel String) : IO Unit := do
  let task ← Channel.recv ch
  let msg ← task.get
  match msg with
  | some s => IO.println s
  | none   => IO.println "Channel closed"

def main : IO Unit := do
  let ch : Channel String ← Channel.new
  -- Starte beide Teilnehmer als parallele Tasks
  let _ ← IO.asTask (sender ch)
  let _ ← IO.asTask (receiver ch)
  pure ()
