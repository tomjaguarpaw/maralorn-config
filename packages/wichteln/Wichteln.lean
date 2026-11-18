structure People where
  entries : List (String × String)
  nodup : (entries.map Prod.fst).Nodup
  length_ne_one : entries.length ≠ 1

namespace People

def names (people : People) : List String := people.entries.map Prod.fst

def parseLine (line : String) : Except String (Option (String × String)) :=
  let line := line.trimAscii.toString
  if line.isEmpty then .ok none
  else match line.splitOn "," with
    | [name, addr] => .ok (some (name.trimAscii.toString, addr.trimAscii.toString))
    | _ => .error s!"expected \"name,email\", got \"{line}\""

def parse (csv : String) : Except String People := do
  let entries := (← (csv.splitOn "\n").mapM parseLine).filterMap id
  if nodup : (entries.map Prod.fst).Nodup then
    if length_ne_one : entries.length ≠ 1 then
      pure { entries, nodup, length_ne_one }
    else throw "a draw needs more than one person"
  else throw "names must be unique"

def load (path : System.FilePath) : IO People := do
  match parse (← IO.FS.readFile path) with
  | .ok people => pure people
  | .error msg => throw <| IO.userError s!"{path}: {msg}"

end People

structure Valid (people : People) (m : List (String × String)) : Prop where
  givers : (m.map Prod.fst).Perm people.names
  receivers : (m.map Prod.snd).Perm people.names
  noSelf : ∀ p ∈ m, p.1 ≠ p.2

structure Draw (people : People) (acc : List (String × String)) (avail rest : List String) : Prop where
  givers : (acc.map Prod.fst ++ rest).Perm people.names
  receivers : (acc.map Prod.snd ++ avail).Perm people.names
  noSelf : ∀ p ∈ acc, p.1 ≠ p.2
  last : ∀ x, rest = [x] → x ∉ avail

namespace Draw

variable {people : People} {acc : List (String × String)} {avail rest : List String} {next c : String}

theorem nodupGivers (h : Draw people acc avail rest) : rest.Nodup :=
  (h.givers.nodup_iff.2 people.nodup).sublist (List.sublist_append_right _ _)

theorem nodupAvail (h : Draw people acc avail rest) : avail.Nodup :=
  (h.receivers.nodup_iff.2 people.nodup).sublist (List.sublist_append_right _ _)

theorem length_eq (h : Draw people acc avail rest) : avail.length = rest.length := by
  have := h.givers.length_eq
  have := h.receivers.length_eq
  simp at *
  omega

theorem pickable (h : Draw people acc avail (next :: rest)) : 0 < (avail.erase next).length := by
  have hl := h.length_eq
  rw [List.length_erase]
  cases rest with
  | nil => simp [h.last next rfl] at *; omega
  | cons => split <;> simp at hl <;> omega

theorem finish (h : Draw people acc avail []) : Valid people acc where
  givers := by simpa using h.givers
  receivers := by
    have : avail = [] := List.eq_nil_of_length_eq_zero (by simpa using h.length_eq)
    simpa [this] using h.receivers
  noSelf := h.noSelf

theorem step (h : Draw people acc avail (next :: rest)) (hc : c ∈ avail) (hne : c ≠ next)
    (hlast : ∀ x, rest = [x] → x ∈ avail → x = c) :
    Draw people ((next, c) :: acc) (avail.erase c) rest where
  givers := by simpa using List.perm_middle.symm.trans h.givers
  receivers := by
    simpa using List.perm_middle.symm.trans
      (((List.perm_cons_erase hc).append_left _).symm.trans h.receivers)
  noSelf := by
    intro p hp
    simp only [List.mem_cons] at hp
    rcases hp with rfl | hp
    · exact hne.symm
    · exact h.noSelf p hp
  last := by
    intro x hx hmem
    have hmem' := List.mem_of_mem_erase hmem
    rw [hlast x hx hmem'] at hmem
    exact h.nodupAvail.not_mem_erase hmem

end Draw

def randBelow (n : Nat) (h : 0 < n) : IO (Fin n) := do
  let bytes ← IO.getRandomBytes 8
  let r := bytes.foldl (fun acc b => acc * 256 + b.toNat) 0
  pure ⟨r % n, Nat.mod_lt _ h⟩

def pick (next : String) (avail : List String) (hnd : avail.Nodup)
    (hpos : 0 < (avail.erase next).length) : IO { c // c ∈ avail ∧ c ≠ next } := do
  let i ← randBelow _ hpos
  let c := (avail.erase next)[i]
  have := (hnd.mem_erase_iff.1 (List.getElem_mem i.isLt))
  pure ⟨c, this.2, this.1⟩

def go (people : People) (acc : List (String × String)) (avail : List String) :
    (rest : List String) → Draw people acc avail rest → IO { m // Valid people m }
  | [], h => pure ⟨acc, h.finish⟩
  | [next], h => do
    let ⟨c, hc, hne⟩ ← pick next avail h.nodupAvail h.pickable
    go people _ _ [] (h.step hc hne (by simp))
  | next :: p2 :: rest, h =>
    if hp : rest = [] ∧ p2 ∈ avail then
      have hne : p2 ≠ next := by
        have := h.nodupGivers
        simp at this
        exact fun e => this.1.1 (e ▸ rfl)
      go people _ _ (p2 :: rest) (h.step hp.2 hne (by simp_all))
    else do
      let ⟨c, hc, hne⟩ ← pick next avail h.nodupAvail h.pickable
      go people _ _ (p2 :: rest) (h.step hc hne (by simp_all))

def mapping (people : People) : IO { m // Valid people m } :=
  go people [] people.names people.names
    { givers := by simp
      receivers := by simp
      noSelf := by simp
      last := fun x hx => absurd (by simpa [People.names] using congrArg List.length hx)
        people.length_ne_one }

def fileName (name : String) : System.FilePath := name ++ ".txt"

def justifyLeft (n : Nat) (s : String) : String :=
  s.pushn ' ' (n - s.length)

def create (people : People) : IO Unit := do
  let ⟨m, _⟩ ← mapping people
  for (giver, receiver) in m do
    IO.FS.writeFile (fileName giver) (justifyLeft 15 receiver)

def unlines (ls : List String) : String :=
  String.join (ls.map (· ++ "\n"))

def sendMail (to body : String) : IO Unit := do
  let message := unlines ["To: " ++ to, "Subject: Weihnachtsgeschenk", body]
  let child ← IO.Process.spawn { cmd := "msmtp", args := #["-t"], stdin := .piped }
  let (stdin, child) ← child.takeStdin
  stdin.putStr message
  stdin.flush
  let exitCode ← child.wait
  unless exitCode == 0 do
    throw <| IO.userError s!"msmtp failed with exit code {exitCode}"

def send (people : People) : IO Unit := do
  for (giver, addr) in people.entries do
    if addr == "" then
      IO.println s!"Not sending mail to {giver}"
    else
      let receiver := (← IO.FS.readFile (fileName giver)).trimAscii.toString
      sendMail addr <| unlines
        [ s!"Liebe:r {giver},", ""
        , s!"Du darfst {receiver} ein Geschenk machen.", ""
        , "Liebe Grüße", "der Zufallsgenerator" ]

def main : List String → IO Unit
  | ["create", path] => do create (← People.load path)
  | ["send", path] => do send (← People.load path)
  | _ => throw <| IO.userError "usage: wichteln (create|send) PEOPLE.csv"
