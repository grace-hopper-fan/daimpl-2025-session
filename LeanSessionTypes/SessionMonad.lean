import LeanSessionTypes.BasicTypes
import Std.Sync.Channel
import LeanSessionTypes.OneShotChannel

open SessionType
open MsgType
open OneShotChannel

abbrev x := ReaderM Nat
def test: x Nat := do
  let s <- read
  return 2

--def SessionM := ReaderT (Std.CloseableChannel ChanMsg) IO -- Composition of ReaderT Monad and IO Monad

--def temp (o1 o2: Option Nat) := do
  --let a <- o1
  --let b <- o2
  --pure (a + b)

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
