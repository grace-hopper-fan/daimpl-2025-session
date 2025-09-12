import LeaST.BasicTypes
set_option linter.unusedVariables false

def Fin.opposite (i : Fin n) : Fin n :=
  ⟨n - 1 - i, by omega⟩

/--
`CmdStack n A` is a run-time stack with maximum recursive depth `n`.
For every `i : Fin n` the stack contains:
1. A SessionType `S : SessionType n`,
2. A command containing the same SessionType `Cmd A (Fin.val (opposite i)) S`.

It is used to keep track of the SessionTypes, which have to be executed in the next recursive stacks.
-/
def CmdStack (n : Nat) (A : Type) : Type :=
  (i : Fin (n)) → Σ S : SessionType i.opposite, Cmd A i.opposite S

/-
  A default command stack that can be used as a starting point for recursive programs.
  It contains only the empty session type and the CLOSE command.
-/
def defaultCmdStack {n : Nat} {A : Type} : CmdStack n A :=
  fun i => ⟨(SessionType.Eps : SessionType i.opposite), (Cmd.CLOSE : Cmd A i.opposite SessionType.Eps)⟩

/-
  CmdCont is a pair of a CmdStack and the application state.
  It is needed for the interpretation of the continue command to invoke the interpreter on the loop command from the stack.
-/
def CmdCont (A : Type) : Type :=
  Σ (n : Nat), (CmdStack (n + 1) A × A)

/-
  A utility function to print the current state of a command stack.
-/
def printCmdStack {n : Nat} {A : Type} (stack : CmdStack n A) : String :=
  String.intercalate "\n" <|
    (List.finRange n).map fun i =>
      let ⟨S, cmd⟩ := stack i
      s!"Stack[{i.val}]: SessionType = \"{toString S}\""
