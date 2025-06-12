import LeanSessionTypes.BasicTypes
import Std.Sync.Channel
import LeanSessionTypes.OneShotChannel

open SessionType
open MsgType
open OneShotChannel

structure SessionM (S : SessionType) (α : Type) where
  run : StateT (Std.CloseableChannel ChanMsg) IO α

instance : Monad (SessionM S) where
  pure a := ⟨pure a⟩
  bind m f := ⟨do
    let result ← m.run
    (f result).run⟩


def runSession {S : SessionType} {α : Type} (ch : Std.CloseableChannel ChanMsg) (session : SessionM S α) : IO α :=
  session.run.run' ch


def send {T : MsgType} {S : SessionType} (msg : Nat) : SessionM (Send T S) Unit :=
  ⟨do
    let ch ← get
    let chanMsg := ChanMsg.mk msg
    let _ ← ch.send chanMsg
    pure ()⟩
