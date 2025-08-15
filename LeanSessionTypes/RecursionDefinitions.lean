import LeanSessionTypes.BasicTypes

namespace CmdStack

/--
`opposite i` gibt den gegenüberliegenden Index `i` innerhalb eines `Fin n` zurück.
Wird z. B. verwendet, um in einer rekursiven Struktur wie einer Loop-Konstruktion
die „andere Seite“ einer Verbindung zu finden. Der Wert ist `(n - 1 - i)`.

Beispiel:
- Für `n = 5` und `i = 0` ergibt sich `opposite i = 4`.
- Für `n = 5` und `i = 2` ergibt sich `opposite i = 2` (Mitte).
-/
def opposite {n : Nat} (i : Fin n) : Fin n :=
  ⟨n - 1 - i.val, by omega⟩

/- hätte fast funktioniert, am h_pos hing es aber
def opposite {n : Nat} (i : Fin n) : Fin n :=
  ⟨n - 1 - i.val, by
    -- i ist immer kleiner als n
    have h_lt : i.val < n := i.isLt
    -- daher ist n > 0
    have h_pos : 0 < n := Nat.lt_of_le_of_lt (Nat.zero_le _) h_lt
    -- 1) obere Schranke: n - 1 - i.val ≤ n - 1
    have h_le : n - 1 - i.val ≤ n - 1 := Nat.sub_le _ _
    -- 2) n - 1 < n, wenn n > 0
    have h_pred_lt : n - 1 < n := Nat.sub_lt_of_pos_le h_pos (Nat.le_refl 1)
    -- kombinieren
    exact Nat.lt_of_le_of_lt h_le h_pred_lt⟩
-/

-- toN: Fin n → Nat (einfach die val-Funktion)
def toN {n : Nat} (i : Fin n) : Nat := i.val


/--
`CmdStack n A` ist ein Laufzeit-Stack für Kommandos mit maximaler Rekursionstiefe `n`.
Für jeden Index `i : Fin n` enthält der Stack:
1. Einen existenziellen Session-Typ `S : SessionType n`,
2. Einen Befehl `Cmd A (Fin.val (opposite i)) S`.

Dies wird genutzt, um bei `LOOP`-Befehlen den Kontrollfluss zu sichern und
bei `CONTINUE i` den passenden gespeicherten Loop wieder aufzunehmen.
-/
def CmdStack (n : Nat) (A : Type) : Type :=
  (i : Fin n) → Σ S : SessionType n, Cmd A (toN (opposite i)) S



/--
Liftet einen SessionType von n gebundenen Variablen zu n+1 gebundenen Variablen.
Alle Variablen-Indizes bleiben gleich, aber der Typ kann jetzt eine zusätzliche
Variable am "Ende" des Scopes referenzieren.
-/
def liftSessionType {n : Nat} : SessionType n → SessionType (n + 1)
| SessionType.Send M S => SessionType.Send M (liftSessionType S)
| SessionType.Recv T S => SessionType.Recv T (liftSessionType S)
| SessionType.Eps => SessionType.Eps
| SessionType.Select Si => SessionType.Select (fun i => liftSessionType (Si i))
| SessionType.Choice Si => SessionType.Choice (fun i => liftSessionType (Si i))
| SessionType.Mu S => SessionType.Mu (liftSessionType S)
| SessionType.Var i => SessionType.Var (Fin.castSucc i)


/--
Liftet ein Cmd von SessionType n zu SessionType (n + 1).
Alle Typvariablen-Referenzen werden entsprechend angepasst.
-/
def liftCmd {A : Type} {n : Nat} {S : SessionType n} : Cmd A n S → Cmd A (n + 1) (liftSessionType S)
| Cmd.CLOSE => Cmd.CLOSE
| Cmd.SEND f cont => Cmd.SEND f (liftCmd cont)
| Cmd.RECV f cont => Cmd.RECV f (liftCmd cont)
| Cmd.SELECT i cont => Cmd.SELECT i (liftCmd cont)
--| Cmd.DSELECT getl conts => Cmd.DSELECT getl (fun i => liftCmd (conts i))
--| Cmd.CHOICE k h conts => Cmd.CHOICE k h (fun i => liftCmd (conts i))
| Cmd.LOOP cont => Cmd.LOOP (liftCmd cont)
| Cmd.CONTINUE i => Cmd.CONTINUE (Fin.castSucc i)
| Cmd.UNROLL cont1 cont2 => Cmd.UNROLL (liftCmd cont1) (liftCmd cont2)
termination_by cmd => sizeOf cmd


def push {A : Type} {n : Nat} {S : SessionType n} (stack : CmdStack n A) (cmd : Cmd A n S) : CmdStack (n + 1) A :=
  fun i : Fin (n + 1) =>
    if h : i.val < n then
      -- i entspricht einem Index in der ursprünglichen CmdStack
      let old_i : Fin n := ⟨i.val, h⟩
      let ⟨old_S, old_cmd⟩ := stack old_i
      ⟨liftSessionType old_S, liftCmd old_cmd⟩
    else
      -- i ist der neue Index (= n), füge das neue Kommando hinzu
      ⟨liftSessionType S, liftCmd cmd⟩

def pop1 {A : Type} {n : Nat} (stack : CmdStack (n + 1) A) : CmdStack n A := sorry

def pop {A : Type} {n : Nat} (stack : CmdStack (n + 1) A) (i : Fin (n + 1)) : CmdStack (toN (opposite i) + 1) A := sorry

def CmdCont (A : Type) : Type :=
  Σ n : Nat, CmdStack (n + 1) A × A

end CmdStack
