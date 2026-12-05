/-! MCP's stdio framing: one JSON-RPC message per line, no newline inside one.  Bytes arrive in
chunks cut anywhere (inside a message, inside a UTF-8 character); `Framer.push` returns the complete
lines and keeps the rest.

What is proved, so that no test has to find it:
- every line returned holds no newline byte (`push_lines_noNl`), and neither does what is kept, which
  the `Framer` carries as a proof (`Framer.noNl`);
- no byte is lost or made up: the lines, each with its newline, then what is kept, are the bytes
  received (`splitFrom_bytes`);
- every index is in bounds by proof, so the scan has no bounds checks at run time.

A chunk is scanned once: what is kept has no newline (its proof says so), so the scan of the next
chunk starts where the kept bytes end. -/
namespace FamiliarMcp.Frame

/-- The newline byte. -/
abbrev nl : UInt8 := 10

/-- `b` holds no newline. -/
def NoNl (b : ByteArray) : Prop := ∀ (k : Nat) (h : k < b.size), b[k] ≠ nl

/-- The first newline in `a` at or after `i`. -/
def findNl (a : ByteArray) (i : Nat) : Option Nat :=
  if h : i < a.size then
    if a[i] = nl then some i else findNl a (i + 1)
  else none
termination_by a.size - i

theorem findNl_some {a : ByteArray} {i j : Nat} (e : findNl a i = some j) :
    i ≤ j ∧ ∃ h : j < a.size, a[j] = nl ∧ ∀ (k : Nat) (hk : k < a.size), i ≤ k → k < j → a[k] ≠ nl := by
  induction i using findNl.induct a with
  | case1 i h hnl =>
    simp only [findNl.eq_1 a i, h, hnl, dite_true, ite_true] at e
    cases e
    exact ⟨Nat.le_refl _, h, hnl, fun k _ hk1 hk2 => absurd hk2 (Nat.not_lt.mpr hk1)⟩
  | case2 i h hnl ih =>
    simp only [findNl.eq_1 a i, h, hnl, dite_true, ite_false] at e
    obtain ⟨hle, hj, hjnl, hbefore⟩ := ih e
    refine ⟨Nat.le_of_succ_le hle, hj, hjnl, fun k hk hik hkj => ?_⟩
    rcases Nat.eq_or_lt_of_le hik with rfl | hlt
    · exact hnl
    · exact hbefore k hk hlt hkj
  | case3 i h =>
    simp only [findNl.eq_1 a i, h, dite_false] at e
    cases e

theorem findNl_none {a : ByteArray} {i : Nat} (e : findNl a i = none) :
    ∀ (k : Nat) (hk : k < a.size), i ≤ k → a[k] ≠ nl := by
  induction i using findNl.induct a with
  | case1 i h hnl =>
    simp only [findNl.eq_1 a i, h, hnl, dite_true, ite_true] at e
    cases e
  | case2 i h hnl ih =>
    simp only [findNl.eq_1 a i, h, hnl, dite_true, ite_false] at e
    intro k hk hik
    rcases Nat.eq_or_lt_of_le hik with rfl | hlt
    · exact hnl
    · exact ih e k hk hlt
  | case3 i h =>
    intro k hk hik
    exact absurd (Nat.lt_of_le_of_lt hik hk) h

/-- The lines of `a` from `start` on, the first newline searched from `scan` (the bytes between
`start` and `scan` are known to hold none), added to `acc`; and the bytes after the last newline. -/
def splitFrom (a : ByteArray) (start scan : Nat) (acc : Array ByteArray) : Array ByteArray × ByteArray :=
  match e : findNl a scan with
  | some j =>
    have : a.size - (j + 1) < a.size - scan := by
      obtain ⟨hle, hj, -⟩ := findNl_some e
      omega
    splitFrom a (j + 1) (j + 1) (acc.push (a.extract start j))
  | none => (acc, a.extract start a.size)
termination_by a.size - scan

/-- Bytes of `a` from `start` to before `stop` hold no newline. -/
def Clean (a : ByteArray) (start stop : Nat) : Prop :=
  ∀ (k : Nat) (hk : k < a.size), start ≤ k → k < stop → a[k] ≠ nl

theorem noNl_extract {a : ByteArray} {start stop : Nat} (h : Clean a start stop) :
    NoNl (a.extract start stop) := by
  intro k hk
  rw [ByteArray.getElem_extract]
  rw [ByteArray.size_extract] at hk
  exact h _ (by omega) (by omega) (by omega)

/-- Every line `splitFrom` returns, and the rest, hold no newline. -/
theorem splitFrom_noNl {a : ByteArray} {start scan : Nat} {acc : Array ByteArray}
    (hacc : ∀ l ∈ acc, NoNl l) (hclean : Clean a start scan) :
    (∀ l ∈ (splitFrom a start scan acc).1, NoNl l) ∧ NoNl (splitFrom a start scan acc).2 := by
  induction start, scan, acc using splitFrom.induct a with
  | case1 start scan acc j e _ ih =>
    unfold splitFrom
    split
    · rename_i j' e'
      rw [e] at e'
      cases e'
      obtain ⟨hle, hj, -, hbefore⟩ := findNl_some e
      apply ih
      · intro l hl
        rcases Array.mem_push.mp hl with hl | rfl
        · exact hacc l hl
        · exact noNl_extract fun k hk h1 h2 =>
            if hks : k < scan then hclean k hk h1 hks else hbefore k hk (by omega) h2
      · intro k _ h1 h2; omega
    · simp_all
  | case2 start scan acc e =>
    unfold splitFrom
    split
    · simp_all
    · refine ⟨hacc, noNl_extract fun k hk h1 _ => ?_⟩
      exact if hks : k < scan then hclean k hk h1 hks else findNl_none e k hk (by omega)

/-- The bytes of some lines, each followed by its newline. -/
def joinLines (ls : List ByteArray) : List UInt8 :=
  ls.flatMap (fun l => l.data.toList ++ [nl])

/-- No byte lost or made up: the lines found, each with its newline, then the rest, are the bytes
of `a` from `start` (after the lines already in `acc`). -/
theorem splitFrom_bytes {a : ByteArray} {start scan : Nat} {acc : Array ByteArray}
    (hs : start ≤ scan) :
    joinLines (splitFrom a start scan acc).1.toList ++ (splitFrom a start scan acc).2.data.toList =
      joinLines acc.toList ++ (a.extract start a.size).data.toList := by
  induction start, scan, acc using splitFrom.induct a with
  | case1 start scan acc j e _ ih =>
    unfold splitFrom
    split
    · rename_i j' e'
      rw [e] at e'
      cases e'
      obtain ⟨hle, hj, hjnl, -⟩ := findNl_some e
      rw [ih (Nat.le_refl _)]
      have h1 := ByteArray.extract_eq_extract_append_extract (a := a) (i := start) (k := a.size) j
        (by omega) (by omega)
      have h2 := ByteArray.extract_eq_extract_append_extract (a := a) (i := j) (k := a.size) (j + 1)
        (by omega) (by omega)
      rw [h1, h2, ByteArray.extract_add_one (by omega)]
      simp [joinLines, ByteArray.data_append, List.data_toByteArray, hjnl]
    · simp_all
  | case2 start scan acc e =>
    unfold splitFrom
    split
    · simp_all
    · rfl

/-- Bytes received but not yet a whole line; they hold no newline, by proof. -/
structure Framer where
  pending : ByteArray := .empty
  noNl : NoNl pending := by intro k h; simp at h

instance : Inhabited Framer := ⟨{}⟩

/-- Add `chunk`; the complete lines, in order, and what is kept. -/
def Framer.push (f : Framer) (chunk : ByteArray) : Array ByteArray × Framer :=
  let buf := f.pending ++ chunk
  have hclean : Clean buf 0 f.pending.size := fun k hk _ h2 => by
    have : buf[k] = f.pending[k] := ByteArray.getElem_append_left h2
    rw [this]
    exact f.noNl k h2
  let r := splitFrom buf 0 f.pending.size #[]
  (r.1, { pending := r.2, noNl := (splitFrom_noNl (by simp) hclean).2 })

/-- Every line `push` returns holds no newline. -/
theorem push_lines_noNl (f : Framer) (chunk : ByteArray) : ∀ l ∈ (f.push chunk).1, NoNl l := by
  intro l hl
  have hclean : Clean (f.pending ++ chunk) 0 f.pending.size := fun k hk _ h2 => by
    have : (f.pending ++ chunk)[k] = f.pending[k] := ByteArray.getElem_append_left h2
    rw [this]
    exact f.noNl k h2
  exact (splitFrom_noNl (by simp) hclean).1 l hl

/-- How many bytes are kept. -/
def Framer.size (f : Framer) : Nat := f.pending.size

end FamiliarMcp.Frame
