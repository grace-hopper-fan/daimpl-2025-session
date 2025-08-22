import LeanSessionTypes.BasicTypes

open SessionType
open MsgType


/-!
  Dualitätsrelation: Zwei Endpunkte eines Kanals müssen duale Protokolle sprechen
-/

inductive Dual : SessionType -> SessionType -> Prop
| send_recv : ∀ {a r s}, Dual (Send a r) (Recv a s) → Dual (Recv a s) (Send a r)
| recv_send : ∀ {a r s}, Dual (Recv a r) (Send a s) → Dual (Send a s) (Recv a r)
| eps : Dual Eps Eps
| select_choice : ∀ {k Si}, (i : Fin k) → Dual (Select Si) (Choice Si) → Dual (Choice Si) (Select Si)
| choice_select : ∀ {k Si}, (i : Fin k) → Dual (Choice Si) (Select Si) → Dual (Select Si) (Choice Si)

def checkType : MsgType -> MsgType -> Bool
| MsgType.int, MsgType.int => true
| MsgType.bool, MsgType.bool => true
| _, _ => false

/-def checkAllDual {k : Nat} (r s : Fin k → SessionType) : Bool :=
  (List.range k).all fun i =>
    let fi : Fin k := ⟨i, by simp [List.mem_range]⟩
    checkDual (r fi) (s fi)-/


-- Funktion, die prüft, ob zwei Session Types dual sind
def checkDual : SessionType -> SessionType -> Bool
| Send T1 r, Recv T2 s => (checkType T1 T2 && checkDual r s)
| Recv T1 r, Send T2 s => (checkType T1 T2 && checkDual r s)
| Eps, Eps => true
--| Select r, Choice s => checkAllDualRec r s
--| Choice r, Select s => checkAllDualRec r s
| _, _ => false


/-!
-- Funktion, die den dualen Session Type zu einem gegebenen Session Type generiert
def generateDual : SessionType → SessionType
| Send a r   => Recv a (generateDual r)
| Recv a r   => Send a (generateDual r)
| Eps        => Eps
| Choice r s => Offer (generateDual r) (generateDual s)
| Offer r s  => Choice (generateDual r) (generateDual s)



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
-/
