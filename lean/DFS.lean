/-!
# `Graph.hs` の `dfsReachMultiM` の正しさの証明

Haskell の実装（`src/Graph.hs` の `dfsReachMultiM`）を純粋関数としてそのまま写し、次を証明する。

* 停止性: ループは必ず終わる。
* `dfs_visited_iff`: 終了後の visited は「元から True の頂点」∪「元の visited を通らずに
  始点から到達できる頂点」にちょうど等しい。
* `dfs_new_iff` / `dfs_new_nodup`: 戻り値は「今回新たに True にした頂点」ちょうどで、重複がない。

`dfsReach` / `dfsReachMulti` は visited の初期値が全部 False の特殊ケース（`dfsReach_iff`）。

Mathlib は使わず、Lean 本体だけで証明している。

## Haskell との対応

```haskell
dfsReachMultiM getNext visited = go []
  where
    go acc [] = return acc
    go acc (v : st) =
      readArray visited v >>= \seen ->
        if seen
          then go acc st
          else writeArray visited v True >> go (v : acc) (getNext v ++ st)
```

| Haskell                          | Lean                    |
| -------------------------------- | ----------------------- |
| 配列の範囲 `(0, n - 1)`          | `n`                     |
| `getNext v`（範囲内に限る）      | `nbrs n adj v`          |
| `visited :: a i Bool`            | `vis : Nat → Bool`      |
| スタック `v : st`                | `stack : List Nat`      |
| 戻り値 `acc`                     | `acc : List Nat`        |

範囲外の頂点を `readArray` すると Haskell は実行時エラーになる。
Lean 版ではその頂点を読み飛ばし、定理の側でも範囲内の頂点だけを考える。
-/

namespace DFS

/-! ## 定義 -/

section Defs

variable (n : Nat) (adj : Nat → List Nat)

/-- 範囲内に絞った隣接リスト。 -/
def nbrs (u : Nat) : List Nat := (adj u).filter (fun v => decide (v < n))

/-- `Reach n adj V0 starts v`: 元の visited `V0` で False の頂点だけを通って、
始点から `v` に到達できる（`v` 自身も False）。 -/
inductive Reach (V0 : Nat → Bool) (starts : List Nat) : Nat → Prop
  | start {v : Nat} : v ∈ starts → v < n → V0 v = false → Reach V0 starts v
  | step {u v : Nat} : Reach V0 starts u → v ∈ nbrs n adj u → V0 v = false → Reach V0 starts v

/-- DFS の状態。 -/
structure St where
  vis : Nat → Bool
  stack : List Nat
  acc : List Nat

/-- 未訪問の頂点 `v` を訪問する（`writeArray visited v True >> go (v : acc) (getNext v ++ st)`）。 -/
def visitNew (s : St) (v : Nat) (st : List Nat) : St :=
  { vis := fun x => if x = v then true else s.vis x
    stack := nbrs n adj v ++ st
    acc := v :: s.acc }

/-- 範囲内の未訪問頂点の数（停止性の測度に使う）。 -/
def unvisited (vis : Nat → Bool) : Nat := (List.range n).countP (fun v => !vis v)

theorem countP_le {p q : Nat → Bool} (hpq : ∀ x, q x = true → p x = true) :
    ∀ l : List Nat, l.countP q ≤ l.countP p
  | [] => by simp
  | a :: l => by
    have ih := countP_le hpq l
    have ha := hpq a
    simp only [List.countP_cons]
    cases hq : q a <;> cases hp : p a <;> simp_all <;> omega

theorem countP_lt {p q : Nat → Bool} (hpq : ∀ x, q x = true → p x = true) :
    ∀ (l : List Nat) (y : Nat), y ∈ l → p y = true → q y = false → l.countP q < l.countP p
  | [], _, hy, _, _ => by simp at hy
  | a :: l, y, hy, hpy, hqy => by
    have hle := countP_le hpq l
    have ha := hpq a
    simp only [List.countP_cons]
    rcases List.mem_cons.mp hy with rfl | hy'
    · rw [hpy, hqy]; simp; omega
    · have ih := countP_lt hpq l y hy' hpy hqy
      cases hq : q a <;> cases hp : p a <;> simp_all <;> omega

/-- 未訪問の頂点を訪問すると未訪問数が減る。 -/
theorem visitNew_decreases (s : St) (v : Nat) (st : List Nat) (hv : v < n ∧ s.vis v = false) :
    Prod.Lex (· < ·) (· < ·)
      (unvisited n (visitNew n adj s v st).vis, (visitNew n adj s v st).stack.length)
      (unvisited n s.vis, s.stack.length) := by
  apply Prod.Lex.left
  unfold unvisited
  apply countP_lt _ (List.range n) v (List.mem_range.mpr hv.1)
  · simp [hv.2]
  · simp [visitNew]
  · intro x hx
    simp only [visitNew] at hx
    by_cases hxv : x = v
    · subst hxv; simp at hx
    · simpa [hxv] using hx

/-- 訪問済み（または範囲外）の頂点を捨てると、スタックが 1 短くなる。 -/
theorem skip_decreases (s : St) (v : Nat) (st : List Nat) (h : s.stack = v :: st) :
    Prod.Lex (· < ·) (· < ·)
      (unvisited n ({ s with stack := st } : St).vis, ({ s with stack := st } : St).stack.length)
      (unvisited n s.vis, s.stack.length) := by
  apply Prod.Lex.right
  rw [h]; simp

/-- DFS のメインループ（`go`）。 -/
def loop (s : St) : St :=
  match _h : s.stack with
  | [] => s
  | v :: st =>
    if _hv : v < n ∧ s.vis v = false then loop (visitNew n adj s v st)
    else loop { s with stack := st }
termination_by (unvisited n s.vis, s.stack.length)
decreasing_by
  · exact visitNew_decreases n adj s _ _ ‹_›
  · exact skip_decreases n s _ _ ‹_›

/-- 初期状態: visited は呼び出し側から渡された `V0`、スタックは始点リスト。 -/
def init (V0 : Nat → Bool) (starts : List Nat) : St := { vis := V0, stack := starts, acc := [] }

/-- `dfsReachMultiM`: 終了後の visited と、戻り値（新たに True にした頂点）。 -/
def dfsReachMultiM (V0 : Nat → Bool) (starts : List Nat) : (Nat → Bool) × List Nat :=
  let s := loop n adj (init V0 starts)
  (s.vis, s.acc)

/-- `dfsReachMulti`（visited の初期値が全部 False）。 -/
def dfsReach (starts : List Nat) : Nat → Bool := (dfsReachMultiM n adj (fun _ => false) starts).1

end Defs

/-! ## 不変条件 -/

section Proofs

variable {n : Nat} {adj : Nat → List Nat} {V0 : Nat → Bool} {starts : List Nat}

theorem Reach.unvisited {v : Nat} (h : Reach n adj V0 starts v) : V0 v = false := by
  cases h with
  | start _ _ h => exact h
  | step _ _ h => exact h

theorem nbrs_lt {u w : Nat} (h : w ∈ nbrs n adj u) : w < n := by
  simp [nbrs, List.mem_filter] at h; exact h.2

/-- DFS の不変条件。 -/
structure Inv (n : Nat) (adj : Nat → List Nat) (V0 : Nat → Bool) (starts : List Nat) (s : St) :
    Prop where
  /-- 元から True の頂点は True のまま -/
  mono : ∀ v, V0 v = true → s.vis v = true
  /-- True の頂点は、元から True か到達可能（健全性） -/
  sound : ∀ v, s.vis v = true → V0 v = true ∨ Reach n adj V0 starts v
  /-- スタック上の範囲内・元 False の頂点は到達可能 -/
  stackSound : ∀ x ∈ s.stack, x < n → V0 x = false → Reach n adj V0 starts x
  /-- 新しく塗った頂点の隣は、塗られているかスタック上にある（完全性の核心） -/
  closed : ∀ u, s.vis u = true → V0 u = false →
    ∀ w ∈ nbrs n adj u, s.vis w = true ∨ w ∈ s.stack
  /-- 範囲内の始点は、塗られているかスタック上にある -/
  startsCovered : ∀ v ∈ starts, v < n → s.vis v = true ∨ v ∈ s.stack
  /-- acc は新しく塗った頂点ちょうど -/
  accMem : ∀ x, x ∈ s.acc ↔ (s.vis x = true ∧ V0 x = false)
  /-- acc に重複はない -/
  accNodup : s.acc.Nodup

theorem init_inv : Inv n adj V0 starts (init V0 starts) where
  mono := fun _ h => h
  sound := fun _ h => Or.inl h
  stackSound := fun _ hx hn hv => Reach.start hx hn hv
  closed := by intro u hu hv; simp [init] at hu; rw [hu] at hv; cases hv
  startsCovered := fun _ hv _ => Or.inr hv
  accMem := by intro x; simp [init]
  accNodup := List.nodup_nil

/-- 未訪問の頂点を訪問しても不変条件は保たれる。 -/
theorem visitNew_inv (s : St) (hI : Inv n adj V0 starts s) (v : Nat) (st : List Nat)
    (h : s.stack = v :: st) (hv : v < n ∧ s.vis v = false) :
    Inv n adj V0 starts (visitNew n adj s v st) := by
  have hV0v : V0 v = false := by
    cases hb : V0 v
    · rfl
    · have := hI.mono v hb; rw [hv.2] at this; cases this
  have hRv : Reach n adj V0 starts v := hI.stackSound v (by rw [h]; simp) hv.1 hV0v
  have hvis : ∀ x, (visitNew n adj s v st).vis x = true ↔ (x = v ∨ s.vis x = true) := by
    intro x; by_cases hx : x = v <;> simp [visitNew, hx]
  have hstack : ∀ x, x ∈ (visitNew n adj s v st).stack ↔ (x ∈ nbrs n adj v ∨ x ∈ st) := by
    intro x; simp [visitNew]
  refine ⟨?_, ?_, ?_, ?_, ?_, ?_, ?_⟩
  · intro x hx; exact (hvis x).2 (Or.inr (hI.mono x hx))
  · intro x hx
    rcases (hvis x).1 hx with rfl | hx
    · exact Or.inr hRv
    · exact hI.sound x hx
  · intro x hx hn hV
    rcases (hstack x).1 hx with hx | hx
    · exact Reach.step hRv hx hV
    · exact hI.stackSound x (by rw [h]; simp [hx]) hn hV
  · intro u hu hV w hw
    rcases (hvis u).1 hu with rfl | hu
    · exact Or.inr ((hstack w).2 (Or.inl hw))
    · rcases hI.closed u hu hV w hw with hw' | hw'
      · exact Or.inl ((hvis w).2 (Or.inr hw'))
      · rw [h] at hw'
        rcases List.mem_cons.mp hw' with rfl | hw'
        · exact Or.inl ((hvis w).2 (Or.inl rfl))
        · exact Or.inr ((hstack w).2 (Or.inr hw'))
  · intro x hx hn
    rcases hI.startsCovered x hx hn with hx' | hx'
    · exact Or.inl ((hvis x).2 (Or.inr hx'))
    · rw [h] at hx'
      rcases List.mem_cons.mp hx' with rfl | hx'
      · exact Or.inl ((hvis x).2 (Or.inl rfl))
      · exact Or.inr ((hstack x).2 (Or.inr hx'))
  · intro x
    show x ∈ v :: s.acc ↔ _
    rw [List.mem_cons, hvis, hI.accMem]
    constructor
    · rintro (rfl | ⟨h1, h2⟩)
      · exact ⟨Or.inl rfl, hV0v⟩
      · exact ⟨Or.inr h1, h2⟩
    · rintro ⟨rfl | h1, h2⟩
      · exact Or.inl rfl
      · exact Or.inr ⟨h1, h2⟩
  · show (v :: s.acc).Nodup
    refine List.nodup_cons.mpr ⟨fun hm => ?_, hI.accNodup⟩
    have := ((hI.accMem v).1 hm).1
    rw [hv.2] at this; cases this

/-- 訪問済み（または範囲外）の頂点を捨てても不変条件は保たれる。 -/
theorem skip_inv (s : St) (hI : Inv n adj V0 starts s) (v : Nat) (st : List Nat)
    (h : s.stack = v :: st) (hv : ¬(v < n ∧ s.vis v = false)) :
    Inv n adj V0 starts { s with stack := st } := by
  have hvis : v < n → s.vis v = true := by
    intro hn
    cases hb : s.vis v
    · exact absurd ⟨hn, hb⟩ hv
    · rfl
  refine ⟨hI.mono, hI.sound, ?_, ?_, ?_, hI.accMem, hI.accNodup⟩
  · intro x hx hn hV
    exact hI.stackSound x (by rw [h]; simp [hx]) hn hV
  · intro u hu hV w hw
    rcases hI.closed u hu hV w hw with hw' | hw'
    · exact Or.inl hw'
    · rw [h] at hw'
      rcases List.mem_cons.mp hw' with rfl | hw'
      · exact Or.inl (hvis (nbrs_lt hw))
      · exact Or.inr hw'
  · intro x hx hn
    rcases hI.startsCovered x hx hn with hx' | hx'
    · exact Or.inl hx'
    · rw [h] at hx'
      rcases List.mem_cons.mp hx' with rfl | hx'
      · exact Or.inl (hvis hn)
      · exact Or.inr hx'

/-- ループ全体: 不変条件が保たれ、終了時にはスタックが空。 -/
theorem loop_spec (s : St) (hI : Inv n adj V0 starts s) :
    Inv n adj V0 starts (loop n adj s) ∧ (loop n adj s).stack = [] := by
  rw [loop]
  split
  · rename_i h; exact ⟨hI, h⟩
  · rename_i v st h
    split
    · rename_i hv
      exact loop_spec (visitNew n adj s v st) (visitNew_inv s hI v st h hv)
    · rename_i hv
      exact loop_spec { s with stack := st } (skip_inv s hI v st h hv)
termination_by (unvisited n s.vis, s.stack.length)
decreasing_by
  · exact visitNew_decreases n adj s _ _ ‹_›
  · exact skip_decreases n s _ _ ‹_›

/-- スタックが空なら、到達可能な頂点は全て塗られている（完全性）。 -/
theorem complete {s : St} (hI : Inv n adj V0 starts s) (hs : s.stack = []) :
    ∀ {v}, Reach n adj V0 starts v → s.vis v = true := by
  intro v hr
  induction hr with
  | start hv hn _ =>
    rcases hI.startsCovered _ hv hn with h | h
    · exact h
    · rw [hs] at h; cases h
  | step hru hw _ ih =>
    rcases hI.closed _ ih hru.unvisited _ hw with h | h
    · exact h
    · rw [hs] at h; cases h

/-! ## 主定理 -/

/-- 終了後の visited = 元の visited ∪ 到達集合。 -/
theorem dfs_visited_iff (v : Nat) :
    (dfsReachMultiM n adj V0 starts).1 v = true ↔ V0 v = true ∨ Reach n adj V0 starts v := by
  obtain ⟨hI, hs⟩ := loop_spec (init V0 starts) (init_inv (n := n) (adj := adj))
  constructor
  · exact hI.sound v
  · rintro (h | h)
    · exact hI.mono v h
    · exact complete hI hs h

/-- 戻り値 = 今回新たに到達した頂点。 -/
theorem dfs_new_iff (v : Nat) :
    v ∈ (dfsReachMultiM n adj V0 starts).2 ↔ Reach n adj V0 starts v := by
  obtain ⟨hI, hs⟩ := loop_spec (init V0 starts) (init_inv (n := n) (adj := adj))
  show v ∈ (loop n adj (init V0 starts)).acc ↔ _
  rw [hI.accMem]
  constructor
  · rintro ⟨h1, h2⟩
    rcases hI.sound v h1 with h | h
    · rw [h] at h2; cases h2
    · exact h
  · intro h
    exact ⟨complete hI hs h, h.unvisited⟩

/-- 戻り値に重複はない。 -/
theorem dfs_new_nodup : (dfsReachMultiM n adj V0 starts).2.Nodup :=
  (loop_spec (init V0 starts) (init_inv (n := n) (adj := adj))).1.accNodup

/-- `dfsReach` / `dfsReachMulti`: True ⇔ 始点から到達可能。 -/
theorem dfsReach_iff (v : Nat) :
    dfsReach n adj starts v = true ↔ Reach n adj (fun _ => false) starts v := by
  unfold dfsReach
  rw [dfs_visited_iff]
  simp

end Proofs

/-! ## 実行例（Graph.hs の doctest と同じ入力） -/

-- >>> dfsReach (1,4) (\x -> case x of 1 -> [2,3]; 2 -> []; 3 -> []; _ -> []) 1 ! 3  ==>  True
#guard dfsReach 5 (fun x => match x with | 1 => [2, 3] | _ => []) [1] 3 == true
-- >>> dfsReach (1,4) (\x -> case x of 1 -> [2]; 2 -> []; _ -> []) 1 ! 4  ==>  False
#guard dfsReach 5 (fun x => match x with | 1 => [2] | _ => []) [1] 4 == false

/-- visited を共有して複数回呼ぶ（`mapM (dfsReachMultiM g vis) qs`）。 -/
def runQueries (n : Nat) (adj : Nat → List Nat) (qs : List (List Nat)) : List (List Nat) :=
  (qs.foldl (fun (vis, out) q =>
    let r := dfsReachMultiM n adj vis q
    (r.1, out ++ [r.2])) ((fun _ => false : Nat → Bool), [])).2

-- >>> let g x = case x of 1 -> [2]; 2 -> [3]; 4 -> [3]; _ -> []
-- >>> mapM (dfsReachMultiM g vis) [[3], [1], [4], [2]]  ==>  [[3],[2,1],[4],[]]
#guard runQueries 5 (fun x => match x with | 1 => [2] | 2 => [3] | 4 => [3] | _ => [])
  [[3], [1], [4], [2]] == [[3], [2, 1], [4], []]

end DFS
