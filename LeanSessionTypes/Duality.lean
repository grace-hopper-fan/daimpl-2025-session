import LeanSessionTypes.BasicTypes


/-!
  Dualitätsrelation: Zwei Endpunkte eines Kanals müssen duale Protokolle sprechen
-/

class Dual (r : Type) (s : Type) : Prop

-- Senden und Empfangen sind dual
instance dual_send {a r s} [Dual r s] : Dual (Send a r) (Recv a s) := ⟨⟩ -- in [] steht, was im Kontext als vorausgesetzt angneommen wird; wenn r und s schon Dual sind, dann ist der Beweis trivial, was durch ⟨⟩ impliziert wird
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
