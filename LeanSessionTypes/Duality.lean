import LeanSessionTypes.BasicTypes

open SessionType
open MsgType


/-!
  Dualitätsrelation: Zwei Endpunkte eines Kanals müssen duale Protokolle sprechen
-/

-- Funktion, die prüft, ob zwei Session Types dual sind
def isDual : SessionType → SessionType → Bool
| Send a r,   Recv b s   => (a == b) && isDual r s
| Recv a r,   Send b s   => (a == b) && isDual r s
| Eps,        Eps        => true
| Choice r1 r2, Offer s1 s2 => isDual r1 s1 && isDual r2 s2
| Offer r1 r2, Choice s1 s2 => isDual r1 s1 && isDual r2 s2
| _,          _          => false

-- Tests
--#eval isDual (Send Int Eps) (Recv Int Eps)
--#eval isDual (Send Int Eps) (Recv Bool Eps)

-- Funktion, die den dualen Session Type zu einem gegebenen Session Type generiert
def generateDual : SessionType → SessionType
| Send a r   => Recv a (generateDual r)
| Recv a r   => Send a (generateDual r)
| Eps        => Eps
| Choice r s => Offer (generateDual r) (generateDual s)
| Offer r s  => Choice (generateDual r) (generateDual s)

-- Tests
def sessType1 : SessionType := Send Int (Recv Bool Eps)
def sessType2 := generateDual sessType1
def dualityCheck := isDual sessType1 sessType2
--#eval sessType2
--#eval dualityCheck -- sollte true sein, wenn die Dualität korrekt implementiert ist


/-!
class Dual (r : SessionType) (s : SessionType) : Prop

-- Senden und Empfangen sind dual
instance dual_send {a r s} [Dual r s] : Dual (SessionType.Send a r) (SessionType.Recv a s) := ⟨⟩ -- in [] steht, was im Kontext als vorausgesetzt angneommen wird; wenn r und s schon Dual sind, dann ist der Beweis trivial, was durch ⟨⟩ impliziert wird
instance dual_recv {a r s} [Dual r s] : Dual (Recv a r) (Send a s) := ⟨⟩

-- Das leere Protokoll ist dual zu sich selbst
instance dual_eps : Dual Eps Eps := ⟨⟩

-- Alternativen sind dual
instance dual_choice {r1 r2 s1 s2} [Dual r1 s1] [Dual r2 s2] : Dual (Choice r1 r2) (Offer s1 s2) := ⟨⟩
instance dual_offer {r1 r2 s1 s2} [Dual r1 s1] [Dual r2 s2] : Dual (Offer r1 r2) (Choice s1 s2) := ⟨⟩

-- if r and s are dual session types ([Dual r s]), then their recursive forms Rec r and Rec s are also dual (Dual (Rec r) (Rec s))
instance dual_rec {r s} [Dual r s] : Dual (Rec r) (Rec s) := ⟨⟩

-- asserts that for any variable v, the session type variable Var v is self-dual (Dual (Var v) (Var v)
instance dual_var {v} : Dual (Var v) (Var v) := ⟨⟩
-/
