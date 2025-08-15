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

def push {A : Type} {n : Nat} {S : SessionType n} (stack : CmdStack n A) (cmd : Cmd A n S) : CmdStack (n + 1) A := sorry

def pop1 {A : Type} {n : Nat} (stack : CmdStack (n + 1) A) : CmdStack n A := sorry

def pop {A : Type} {n : Nat} (stack : CmdStack (n + 1) A) (i : Fin (n + 1)) : CmdStack (toN (opposite i) + 1) A := sorry

def CmdCont (A : Type) : Type :=
  Σ n : Nat, CmdStack (n + 1) A × A

end CmdStack
