import LeanSessionTypes.BasicTypes
set_option linter.unusedVariables false

/--
`opposite i` gibt den gegenüberliegenden Index `i` innerhalb eines `Fin n` zurück.
Wird z. B. verwendet, um in einer rekursiven Struktur wie einer Loop-Konstruktion
die „andere Seite“ einer Verbindung zu finden. Der Wert ist `(n - 1 - i)`.

Beispiel:
- Für `n = 5` und `i = 0` ergibt sich `opposite i = 4`.
- Für `n = 5` und `i = 2` ergibt sich `opposite i = 2` (Mitte).
-/
def opposite {n : Nat} (i : Fin n) : Fin n :=
  ⟨n - 1 - i, by omega⟩

/--
   toN: Fin n → Nat (einfach die val-Funktion)
-/
def toN {n : Nat} (i : Fin n) : Nat := i.val

/--
`CmdStack n A` ist ein Laufzeit-Stack für Kommandos mit maximaler Rekursionstiefe `n`.
Für jeden Index `i : Fin n` enthält der Stack:
1. Einen existenziellen Session-Typ `S : SessionType n`,
2. Einen Befehl `Cmd A (Fin.val (opposite i)) S`.

Dies wird genutzt, um bei `LOOP`-Befehlen den Kontrollfluss zu sichern und
bei `CONTINUE i` den passenden gespeicherten Loop wieder aufzunehmen.
-/
/-def CmdStack (n : Nat) (A : Type) : Type :=
  (i : Fin n) → Σ S : SessionType (toN (opposite i)), Cmd A (toN (opposite i)) S-/

def Fin.opposite (i : Fin n) : Fin n :=
  ⟨n - 1 - i, by omega⟩

def CmdStack (n : Nat) (A : Type) : Type :=
  (i : Fin (n)) → Σ S : SessionType i.opposite, Cmd A i.opposite S

def defaultCmdStack {n : Nat} {A : Type} : CmdStack n A :=
  fun i => ⟨(SessionType.Eps : SessionType i.opposite), (Cmd.CLOSE : Cmd A i.opposite SessionType.Eps)⟩

def CmdCont (A : Type) : Type :=
  Σ (n : Nat), (CmdStack (n + 1) A × A)

def printCmdStack {n : Nat} {A : Type} (stack : CmdStack n A) : String :=
  String.intercalate "\n" <|
    (List.finRange n).map fun i =>
      let ⟨S, cmd⟩ := stack i
      s!"Stack[{i.val}]: SessionType = \"{toString S}\""
