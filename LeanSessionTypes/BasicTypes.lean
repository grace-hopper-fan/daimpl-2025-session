import Lean
import Lean.Elab.Tactic
import Std.Data.HashMap

-- set_option diagnostics true
/-!
  Defines the basic types for communication required by session types
-/

-- Wrapper for the current state of the application
structure ApplicationState (α : Type) where
  values : Std.HashMap String α
  -- all variables of the application sttate, currently we only support string, so the user has to handle wrapping and unwrapping by himself

def mkApplicationState (α : Type) (values: List (String × α)) : ApplicationState (α) :=
  ApplicationState.mk (
    values.foldl (init := Std.HashMap.emptyWithCapacity) (fun acc (name, value) => acc.insert name value) -- holds a default of 8 mappings
  )

-- Supported types for session types
inductive MsgType
| INT : Int → MsgType
| BOOL : Bool → MsgType
deriving BEq, Repr

-- Mapping from MsgType to Lean types
def denoteMsgType : MsgType → Int
| MsgType.INT x    => x
| MsgType.BOOL b   => if b then 1 else 0

-- Helper functions for converting to MsgType
def toMsgTypeInt (x : Int) : MsgType := MsgType.INT x
def toMsgTypeBool (b : Bool) : MsgType := MsgType.BOOL b

/--
  Hilfsfunktion, die den Nachfolger von `n` berechnet.
-/
def suc (n : Nat) : Nat := n + 1

/--
  `n` gibt die Anzahl der Typvariablen im Scope an
-/
inductive SessionType : Nat -> Type where
| Send {n}   : (Int → MsgType) → SessionType n → SessionType n
| Recv {n}   : (Int → MsgType) → SessionType n → SessionType n
| Eps {n}    : SessionType n
| Select {n} : {k : Nat} → (Fin k → SessionType n) → SessionType n
| Choice {n} : {k : Nat} → (Fin k → SessionType n) → SessionType n
| Mu {n}     : SessionType (Nat.succ n) → SessionType n -- öffnet einen neuen Scope
| Var {n}    : Fin n → SessionType n -- Var i referenziert die i-te Typvariable im Scope


-- Cmd describes a program for a session type that works with a local application state.
inductive Cmd (A: Type): Nat → SessionType n → Type where -- A is an ApplicationState
| CLOSE : Cmd A n SessionType.Eps
| SEND {S : SessionType n} : (A → (A × MsgType)) → Cmd A n S → Cmd A n (SessionType.Send M S)  -- nimmt den application state, extrahiert den  Nachrichtenwert (modifiziert ggf) und schickt das über einen Channel
| RECV {S : SessionType n} : (MsgType → A → A) → Cmd A n S → Cmd A n (SessionType.Recv T S) -- empfängt Nachricht, speichert Wert in ApplicationState und gibt den neuen ApplicationState zurück
-- Branching constructs
| SELECT {k : Nat} {Si : Fin k → SessionType n} : (i : Fin k) → Cmd A n (Si i) → Cmd A n (SessionType.Select Si) -- wählt Branch i und führt entsprechendes Kommando aus
| DSELECT {k : Nat} {Si : Fin k → SessionType n} : (getl: A → A × Fin k) → ((i : Fin k) → Cmd A n (Si i)) → Cmd A n (SessionType.Select Si) -- select branch i dynamically
-- TODO: schöner umsetzen, dass k > 0 sein muss
| CHOICE (k : Nat) (h : 0 < k) {Si : Fin k → SessionType n} : ((i : Fin k) → Cmd A n (Si i)) → Cmd A n (SessionType.Choice Si) -- bietet alle Branches an, andere Seite wählt
| LOOP {S : SessionType (Nat.succ n)} : Cmd A (Nat.succ n) S → Cmd A n (SessionType.Mu S) -- führt ein Kommando solange aus, bis der Client schließt
| CONTINUE {n: Nat} : (i : Fin n) → Cmd A n (SessionType.Var i)
| UNROLL {n: Nat} : Cmd A (Nat.succ n) S → Cmd A n (SessionType.Mu S) → Cmd A n (SessionType.Mu S)


namespace CmdStack

/--
  Holds the Loop statements in a stack-like fashion with a list.
  Returns the command for the opposite session to the one with label `i`.
-/
def CmdStack (n: Nat) (A : Type) :=
List (Sigma (fun (S: SessionType n) => (Cmd A n S))) -- Im Paper wird hier tatsächlich ein super umständlicher Stack verwendet. Hat Agda weder einen Listen noch einen Stack Typen?
-- Ich denke hier liegt eines der Probleme, warum push und pop mit n.succ nicht klar kommen. Der Stack lässt nur Cmds mit n zu. Aber wie sonst implementieren?

/--
  Pushes an element to the top of the stack.
-/
def push  {A : Type} {n : Nat} {S : SessionType (n)} (cmd : Cmd A n S) (stack : CmdStack n A) : CmdStack (n) A := -- im Paper wird hier CmdStack (n.succ) A zurückgegeben, aber das mag Lean nicht
  ⟨S, cmd⟩ :: stack

/--
  Pops the top element of the stack.
-/
def pop1 {A : Type} {n : Nat} : CmdStack n A → Option (CmdStack n A × Sigma (fun (S: SessionType n) => Cmd A n S)) -- Hier wird im Paper der Parameter n.succ verwendet, aber nicht in der Rückgabe, das mag lean nicht. Als Parameter funktioniert es auch nicht.
  | (x :: xs) =>
      let newStack: CmdStack n A := xs -- kann man einen neuen Stack erstellen, der mit n-1 statt mit n arbeitet?
      some (newStack , x)
  | []        => none

/--
  Pops the top element of the stack.
-/
def pop {A : Type} {n : Nat} (stack : CmdStack n A) (i: Fin stack.length)  : Option (CmdStack n A × Sigma (fun (S: SessionType n) => Cmd A n S))-- gleiches wie bei pop1
-- Wenn man dem Stack mit jedem neuen pop ein neues n zuweisen würde, könnte man hier vllt irgendwie n == stack.length machen?
  :=
    some (stack.get i, stack.drop i)

end CmdStack
