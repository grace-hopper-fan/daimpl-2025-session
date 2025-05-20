-- Tests für Kommunikationskanäle

import Std.Sync.Channel
import LeanSessionTypes.BasicTypes
import LeanSessionTypes.Duality

/-!
    1. Wie öffnet man einen Channel?
-/

def openChannel : IO Unit := do
  let c ← Std.Channel.new Nat
  IO.println "Channel created"



def sendOtherChannel (c : Std.Channel Nat) :=
    c.send 42

def openChannelOfType (α : Type) : IO (Std.Channel α) :=
  Std.Channel.new α
