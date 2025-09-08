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



  --partial def checkAllDual {k : Nat} (r s : Fin k → SessionType) : Bool :=
    --if k > 0 then (List.finRange k).all fun i => checkDual (r i) (s i)
      --else false

  def getk {k : Nat} (r: Fin k → SessionType) : Nat := k

  def allBranchPairs {k : Nat} (r s : Fin k → SessionType) : List (SessionType × SessionType) :=
  (List.finRange k).map fun i => (r i, s i)

  --def allPairsDual {k : Nat} (r s : Fin k → SessionType) : Bool :=
  --(allBranchPairs r s).all (fun (p : SessionType × SessionType) => checkDual p.1 p.2)

  -- Funktion, die überprüft, ob zwei Session Types dual zueinander sind

  mutual
    def checkDual : SessionType -> SessionType -> Bool
    | Send T1 r, Recv T2 s => (checkType T1 T2 && checkDual r s)
    | Recv T1 r, Send T2 s => (checkType T1 T2 && checkDual r s)
    | Eps, Eps => true
    | Select r, Choice s =>
        let k1 := getk r
        let k2 := getk s

        false --checkAllDual r s
    | Choice r, Select s => false -- checkAllDual r s
    | _, _ => false

    def checkAllDual {k : Nat} (r s : Fin k → SessionType) : Bool :=
      (List.finRange k).all fun i =>
        checkDual (r i) (s i)
  end



-- Funktion, die den dualen Session Type zu einem gegebenen Session Type generiert
/-def generateDual : SessionType → SessionType
| Send a r   => Recv a (generateDual r)
| Recv a r   => Send a (generateDual r)
| Eps        => Eps
| Choice r   => Select (fun i => generateDual (r i))
| Select s   => Choice (fun i => generateDual (s i))
-/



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
