import LeanSessionTypes.BasicTypes

open SessionType

/-- Checks if two message types are equal -/
def checkType : MsgType -> MsgType -> Bool
| MsgType.int, MsgType.int => true
| MsgType.bool, MsgType.bool => true
| MsgType.string, MsgType.string => true
| MsgType.float, MsgType.float => true
| MsgType.customType, MsgType.customType => true
| _, _ => false


/-- Prints an error message for duality checks -/
def printDualError (msg : String) : IO Unit :=
  IO.eprintln s!"\u001b[31m[Duality Error] {msg}\u001b[0m"


/-- Checks if two session types are dual to one another.

This function recursively checks the structure of the session types to determine if they are dual.
For Select and Choice, this function checks all possible branches to ensure that they match.

If they do not match, an error message is printed during evaluation, and false is returned.
Otherwise, the function returns true.
-/
def checkDual : SessionType n → SessionType n → IO Bool
  --| SessionType.Send T1 r, SessionType.Recv T2 s => checkType T1 T2 && checkDual r s
  | SessionType.Send T1 r, SessionType.Recv T2 s =>
  if checkType T1 T2 then
    checkDual r s
  else
    printDualError s!"Send/Recv types not matching: `{T1}` vs `{T2}`" *> pure false
  | SessionType.Recv T1 r, SessionType.Send T2 s =>
  if checkType T1 T2
    then checkDual r s
  else
    printDualError s!"Recv/Send types not matching: `{T1}` vs `{T2}`" *> pure false
  | SessionType.Eps, SessionType.Eps => pure true
  | SessionType.Select r, SessionType.Choice s =>
      -- mit k als explizitem Parameter würde es auch funktionieren, dann kann man das einfach im Pattern Match abgreifen
      let kr := getNumberOfBranches r
      let ks := getNumberOfBranches s
      if h : kr = ks then
        let hFin : Fin kr = Fin ks := by rw [h] -- wir machen aus h einen Typbeweis und casten mit dem Wissen
        (List.finRange kr).allM fun i =>
          checkDual (r i) (s (Eq.mp hFin i))
      else
        printDualError s!"Select/Choice number of branches not matching: `{kr}` vs `{ks}`" *> pure false
  | SessionType.Choice r, SessionType.Select s =>
      let kr := getNumberOfBranches r
      let ks := getNumberOfBranches s
      if h : kr = ks then
        let hFin : Fin kr = Fin ks := by rw [h]
        (List.finRange kr).allM fun i => checkDual (r i) (s (Eq.mp hFin i))
      else
        printDualError s!"Choice/Select number of branches not matching: `{kr}` vs `{ks}`" *> pure false

  | SessionType.Mu r, SessionType.Mu s =>
    checkDual r s

  | SessionType.Var i, SessionType.Var j =>
    if i == j then
      pure true
    else
      printDualError s!"Type variables not matching: `{i}` vs `{j}`" *> pure false

  | s1, s2 =>
    let head1 := match s1 with
      | SessionType.Send _ _   => "Send"
      | SessionType.Recv _ _   => "Recv"
      | SessionType.Eps        => "Eps"
      | SessionType.Select _   => "Select"
      | SessionType.Choice _   => "Choice"
      | SessionType.Mu _       => "Mu"
      | SessionType.Var _      => "Var"

    let head2 := match s2 with
      | SessionType.Send _ _   => "Send"
      | SessionType.Recv _ _   => "Recv"
      | SessionType.Eps        => "Eps"
      | SessionType.Select _   => "Select"
      | SessionType.Choice _   => "Choice"
      | SessionType.Mu _       => "Mu"
      | SessionType.Var _      => "Var"
    printDualError s!"Session Type Command `{head1}` is not dual to `{head2}`" *> pure false


/--
Generates the dual session type to a given session type.
Example usage:
```lean
def x1 : SessionType := Send MsgType.int (Recv MsgType.bool Eps)
def dualX1 : SessionType := generateDual x1
```
-/
def generateDual : SessionType n → SessionType n
| Send a r   => Recv a (generateDual r)
| Recv a r   => Send a (generateDual r)
| Eps        => Eps
| Choice r   => Select (fun i => generateDual (r i))
| Select s   => Choice (fun i => generateDual (s i))
| Mu s       => Mu (generateDual s)
| Var i      => Var i



/- Example session types-/

-- 1st Example
def x1 : SessionType 0 := Send MsgType.int (Recv MsgType.bool Eps)
def x2 : SessionType 0 := Recv MsgType.int (Send MsgType.bool Eps)
def y : SessionType 0 := generateDual x1
--#eval checkDual x1 y -- should be true, since y is the dual of x1
--#eval checkDual x2 y -- should be false, since x2 and y are both the dual of x1 and thus not dual to each other

-- 2nd Example
def simple_atm : SessionType 0 := Send MsgType.int (
    Choice (fun (i : Fin 2) =>
      match i with
      | ⟨0, _⟩ => Select (fun (j : Fin 2) =>
        match j with
        | ⟨0, _⟩ => Send MsgType.int (
          Recv MsgType.int Eps
        )
        | ⟨1, _⟩ => Send MsgType.int Eps
      )
      | ⟨1, _⟩ => Eps
    )
  )

def dualAtm : SessionType 0 := generateDual simple_atm
--#eval checkDual simple_atm dualAtm -- should be true
--#eval checkDual dualAtm simple_atm -- should be true
