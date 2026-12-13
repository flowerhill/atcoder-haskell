/-!
# `Graph.hs` の `bfsDist` の正しさの証明

Haskell の実装（`src/Graph.hs` の `bfsDist`）を
純粋関数としてそのまま写し、次を証明する。

* 停止性: ループは必ず終わる（整礎再帰で定義しているので、Lean が停止を検査している）。
* 正しさ: 結果 `bfsDist n adj starts v` は
  - `some d` ならば `d` は始点集合から `v` への最短距離、
  - `none`（Haskell では `-1`）ならば `v` は到達不能。

Mathlib は使わず、Lean 本体だけで証明している。

## Haskell との対応

| Haskell                                     | Lean                      |
| ------------------------------------------- | ------------------------- |
| `bnds = (0, n - 1)`                         | `n`                       |
| `filter (inRange bnds) (getNext curr)`      | `nbrs n adj curr`         |
| `distance :: STUArray a Int`（未到達は -1） | `dist : Nat → Option Nat` |
| `queueRef :: Seq a`                         | `q : List Nat`            |
| `filterM (\n -> ... writeArray ...)`        | `foldl relax`             |
| `rest Seq.>< Seq.fromList newNeighbors`     | `rest ++ new`             |
-/

namespace BFS

/-! ## 定義 -/

section Defs

variable (n : Nat) (adj : Nat → List Nat)

/-- 範囲内に絞った隣接リスト。Haskell の `filter (inRange bnds) (getNext curr)`。 -/
def nbrs (u : Nat) : List Nat := (adj u).filter (fun v => decide (v < n))

/-- `Walk n adj starts k v`: 始点のどれかから、ちょうど `k` 本の辺で `v` に着く歩道がある。 -/
inductive Walk (starts : List Nat) : Nat → Nat → Prop
  | start {v : Nat} : v ∈ starts → Walk starts 0 v
  | step {k u v : Nat} : Walk starts k u → v ∈ nbrs n adj u → Walk starts (k + 1) v

/-- `d` は `v` への最短距離: 長さ `d` の歩道があり、どの歩道も `d` 以上。 -/
def IsShortest (starts : List Nat) (v d : Nat) : Prop :=
  Walk n adj starts d v ∧ ∀ j, Walk n adj starts j v → d ≤ j

/-- BFS の状態。 -/
structure St where
  dist : Nat → Option Nat
  q : List Nat

/-- `filterM` の 1 要素分: 未訪問なら距離 `D + 1` を書き、新規リストの末尾に足す。 -/
def relax (D : Nat) (st : (Nat → Option Nat) × List Nat) (v : Nat) :
    (Nat → Option Nat) × List Nat :=
  if st.1 v = none then (fun x => if x = v then some (D + 1) else st.1 x, st.2 ++ [v]) else st

/-- ループ 1 回分（`curr Seq.:< rest -> ...`）。 -/
def visit (s : St) (u : Nat) (rest : List Nat) : St :=
  let r := (nbrs n adj u).foldl (relax ((s.dist u).getD 0)) (s.dist, [])
  { dist := r.1, q := rest ++ r.2 }

/-- 範囲内の未訪問頂点の数（停止性の測度に使う）。 -/
def unvisited (d : Nat → Option Nat) : Nat := (List.range n).countP (fun v => (d v).isNone)

/-! ### 停止性に必要な補題（`loop` の定義より前に置く） -/

theorem fold_relax (D : Nat) :
    ∀ (l : List Nat) (d : Nat → Option Nat) (acc : List Nat),
      (∀ x, (l.foldl (relax D) (d, acc)).1 x =
        if d x = none ∧ x ∈ l then some (D + 1) else d x) ∧
      (∀ x, x ∈ (l.foldl (relax D) (d, acc)).2 ↔ x ∈ acc ∨ (d x = none ∧ x ∈ l))
  | [], d, acc => by simp
  | v :: l, d, acc => by
    simp only [List.foldl_cons]
    by_cases hv : d v = none
    · have hr : relax D (d, acc) v =
          (fun x => if x = v then some (D + 1) else d x, acc ++ [v]) := by
        simp [relax, hv]
      rw [hr]
      obtain ⟨ih1, ih2⟩ := fold_relax D l (fun x => if x = v then some (D + 1) else d x) (acc ++ [v])
      refine ⟨fun x => ?_, fun x => ?_⟩
      · rw [ih1 x]
        by_cases hx : x = v
        · subst hx; simp [hv]
        · simp [hx]
      · rw [ih2 x]
        by_cases hx : x = v
        · subst hx; simp [hv]
        · simp [hx]
    · have hr : relax D (d, acc) v = (d, acc) := by simp [relax, hv]
      rw [hr]
      obtain ⟨ih1, ih2⟩ := fold_relax D l d acc
      refine ⟨fun x => ?_, fun x => ?_⟩
      · rw [ih1 x]
        by_cases hx : x = v
        · subst hx; simp [hv]
        · simp [hx]
      · rw [ih2 x]
        by_cases hx : x = v
        · subst hx; simp [hv]
        · simp [hx]

theorem visit_dist (s : St) (u : Nat) (rest : List Nat) (x : Nat) :
    (visit n adj s u rest).dist x =
      if s.dist x = none ∧ x ∈ nbrs n adj u then some ((s.dist u).getD 0 + 1) else s.dist x :=
  (fold_relax _ _ _ _).1 x

theorem visit_q (s : St) (u : Nat) (rest : List Nat) :
    ∃ new, (visit n adj s u rest).q = rest ++ new ∧
      ∀ x, x ∈ new ↔ (s.dist x = none ∧ x ∈ nbrs n adj u) :=
  ⟨_, rfl, fun x => by
    have := (fold_relax ((s.dist u).getD 0) (nbrs n adj u) s.dist []).2 x
    simpa using this⟩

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

/-- ループ 1 回で (未訪問数, キュー長) が辞書式に真に減る。 -/
theorem visit_decreases (s : St) (u : Nat) (rest : List Nat) (h : s.q = u :: rest) :
    Prod.Lex (· < ·) (· < ·)
      (unvisited n (visit n adj s u rest).dist, (visit n adj s u rest).q.length)
      (unvisited n s.dist, s.q.length) := by
  by_cases hex : ∃ v, v ∈ nbrs n adj u ∧ s.dist v = none
  · -- 新しく訪問する頂点がある: 未訪問数が減る
    obtain ⟨v, hv, hnone⟩ := hex
    apply Prod.Lex.left
    unfold unvisited
    have hvn : v < n := by
      simp [nbrs, List.mem_filter] at hv; exact hv.2
    apply countP_lt _ (List.range n) v (List.mem_range.mpr hvn)
    · simp [hnone]
    · rw [visit_dist]; simp [hnone, hv]
    · intro x hx
      rw [visit_dist] at hx
      split at hx
      · simp at hx
      · exact hx
  · -- 新しく訪問する頂点がない: dist は変わらず、キューが 1 短くなる
    have hsame : ∀ x, (visit n adj s u rest).dist x = s.dist x := by
      intro x
      rw [visit_dist]
      split
      · rename_i hc; exact absurd ⟨x, hc.2, hc.1⟩ hex
      · rfl
    have hu : unvisited n (visit n adj s u rest).dist = unvisited n s.dist := by
      unfold unvisited; simp only [hsame]
    obtain ⟨new, hq, hnew⟩ := visit_q n adj s u rest
    have hnil : new = [] := by
      apply List.eq_nil_iff_forall_not_mem.mpr
      intro x hx
      obtain ⟨h1, h2⟩ := (hnew x).1 hx
      exact hex ⟨x, h2, h1⟩
    rw [hu]
    apply Prod.Lex.right
    rw [hq, hnil, h]
    simp

/-- BFS のメインループ（`let loop = do ...`）。 -/
def loop (s : St) : St :=
  match _h : s.q with
  | [] => s
  | u :: rest => loop (visit n adj s u rest)
termination_by (unvisited n s.dist, s.q.length)
decreasing_by exact visit_decreases n adj s _ _ ‹_›

/-- 初期状態: 始点に距離 0 を書き、キューは始点リストそのもの。 -/
def init (starts : List Nat) : St :=
  { dist := fun v => if v ∈ starts then some 0 else none, q := starts }

/-- `bfsDist (0, n - 1) adj starts` に相当する。 -/
def bfsDist (starts : List Nat) : Nat → Option Nat := (loop n adj (init starts)).dist

end Defs

/-! ## 不変条件 -/

section Proofs

variable {n : Nat} {adj : Nat → List Nat} {starts : List Nat}

/-- BFS の不変条件。 -/
structure Inv (n : Nat) (adj : Nat → List Nat) (starts : List Nat) (s : St) : Prop where
  /-- 書き込まれた距離は常に最短距離 -/
  exact : ∀ v d, s.dist v = some d → IsShortest n adj starts v d
  /-- 始点は訪問済み -/
  startsAssigned : ∀ v ∈ starts, s.dist v ≠ none
  /-- キューから出た（処理済みの）頂点の隣接頂点は訪問済み -/
  closed : ∀ u, s.dist u ≠ none → u ∉ s.q → ∀ v ∈ nbrs n adj u, s.dist v ≠ none
  /-- キューは「距離 D の頂点列 ++ 距離 D+1 の頂点列」 -/
  queue : ∃ D A B, s.q = A ++ B ∧ (∀ x ∈ A, s.dist x = some D) ∧ (∀ x ∈ B, s.dist x = some (D + 1))

/-- 鍵となる補題: キュー内の距離が全て k 以上なら、長さ k の歩道で着く頂点は訪問済み。 -/
theorem reach_assigned {s : St} (hI : Inv n adj starts s) :
    ∀ {k v}, Walk n adj starts k v →
      (∀ x ∈ s.q, ∀ dx, s.dist x = some dx → k ≤ dx) → s.dist v ≠ none := by
  intro k v hw
  induction hw with
  | start hv => intro _; exact hI.startsAssigned _ hv
  | @step k u v hwu hv ih =>
    intro hbound
    have hu := ih (fun x hx dx hdx => Nat.le_of_succ_le (hbound x hx dx hdx))
    cases hdu : s.dist u with
    | none => exact absurd hdu hu
    | some du =>
      have hle : du ≤ k := (hI.exact u du hdu).2 k hwu
      have hnq : u ∉ s.q := fun hq => by have := hbound u hq du hdu; omega
      exact hI.closed u hu hnq v hv

theorem init_inv : Inv n adj starts (init starts) where
  exact := by
    intro v d hv
    by_cases hs : v ∈ starts
    · simp [init, hs] at hv
      subst hv
      exact ⟨Walk.start hs, fun j _ => Nat.zero_le j⟩
    · simp [init, hs] at hv
  startsAssigned := by intro v hv; simp [init, hv]
  closed := by
    intro u hu hnq
    by_cases hs : u ∈ starts
    · exact absurd hs hnq
    · simp [init, hs] at hu
  queue := ⟨0, starts, [], by simp [init], fun x hx => by simp [init, hx], by simp⟩

theorem visit_mono (s : St) (u : Nat) (rest : List Nat) (x : Nat) (hx : s.dist x ≠ none) :
    (visit n adj s u rest).dist x ≠ none := by
  rw [visit_dist]; split <;> simp_all

theorem visit_nbrs (s : St) (u : Nat) (rest : List Nat) (v : Nat) (hv : v ∈ nbrs n adj u) :
    (visit n adj s u rest).dist v ≠ none := by
  rw [visit_dist]; split
  · simp
  · rename_i hc
    intro hn
    exact hc ⟨hn, hv⟩

/-- ループ 1 回で不変条件が保たれる。 -/
theorem visit_inv (s : St) (hI : Inv n adj starts s) (u : Nat) (rest : List Nat)
    (h : s.q = u :: rest) : Inv n adj starts (visit n adj s u rest) := by
  -- キュー先頭 u の距離を D とし、キューを (u :: A') ++ B に整える
  obtain ⟨D, A', B, hq, hu, hA, hB⟩ :
      ∃ D A' B, s.q = (u :: A') ++ B ∧ s.dist u = some D ∧
        (∀ x ∈ A', s.dist x = some D) ∧ (∀ x ∈ B, s.dist x = some (D + 1)) := by
    obtain ⟨D, A, B, hq, hA, hB⟩ := hI.queue
    cases A with
    | nil =>
      simp at hq
      rw [h] at hq
      refine ⟨D + 1, rest, [], by simp [h], hB u (by simp [← hq]), ?_, by simp⟩
      intro x hx; exact hB x (by simp [← hq, hx])
    | cons a A' =>
      rw [h] at hq
      simp at hq
      obtain ⟨rfl, rfl⟩ := hq
      exact ⟨D, A', B, by simp [h], hA u (by simp), fun x hx => hA x (by simp [hx]), hB⟩
  have hrest : rest = A' ++ B := by rw [h] at hq; simpa using hq
  have hD : (s.dist u).getD 0 = D := by rw [hu]; rfl
  -- キュー内の距離は全て D 以上
  have hbound : ∀ x ∈ s.q, ∀ dx, s.dist x = some dx → D ≤ dx := by
    intro x hx dx hdx
    rw [hq] at hx
    simp at hx
    rcases hx with rfl | hx | hx
    · rw [hu] at hdx; cases hdx; exact Nat.le_refl _
    · rw [hA x hx] at hdx; cases hdx; exact Nat.le_refl _
    · rw [hB x hx] at hdx; cases hdx; exact Nat.le_succ _
  obtain ⟨new, hq', hnew⟩ := visit_q n adj s u rest
  refine ⟨?_, ?_, ?_, ?_⟩
  · -- exact: 新しく書いた距離 D + 1 も最短距離
    intro v d hv
    rw [visit_dist, hD] at hv
    split at hv
    · rename_i hc
      obtain ⟨hnone, hmem⟩ := hc
      cases hv
      refine ⟨Walk.step (hI.exact u D hu).1 hmem, fun j hj => ?_⟩
      apply Nat.not_lt.mp
      intro hlt
      -- 長さ j ≤ D の歩道があるなら v は既に訪問済みのはず
      have := reach_assigned hI hj (fun x hx dx hdx => by
        have := hbound x hx dx hdx; omega)
      exact this hnone
    · exact hI.exact v d hv
  · -- startsAssigned
    intro v hv
    exact visit_mono s u rest v (hI.startsAssigned v hv)
  · -- closed
    intro x hx hxq v hv
    by_cases hxu : x = u
    · subst hxu; exact visit_nbrs s x rest v hv
    · have hxrest : x ∉ rest := fun hm => hxq (by rw [hq']; exact List.mem_append_left _ hm)
      have hxold : s.dist x ≠ none := by
        intro hn
        apply hxq
        rw [hq']
        apply List.mem_append_right
        apply (hnew x).2
        refine ⟨hn, ?_⟩
        rw [visit_dist] at hx
        split at hx
        · rename_i hc; exact hc.2
        · exact absurd hn hx
      have hxnq : x ∉ s.q := by rw [h]; simp [hxu, hxrest]
      exact visit_mono s u rest v (hI.closed x hxold hxnq v hv)
  · -- queue: A' (距離 D) ++ (B ++ new) (距離 D + 1)
    have keep : ∀ x d, s.dist x = some d → (visit n adj s u rest).dist x = some d := by
      intro x d hx
      rw [visit_dist]; simp [hx]
    refine ⟨D, A', B ++ new, by rw [hq', hrest, List.append_assoc], fun x hx => keep x D (hA x hx), ?_⟩
    intro x hx
    rcases List.mem_append.mp hx with hx | hx
    · exact keep x (D + 1) (hB x hx)
    · obtain ⟨hn, hm⟩ := (hnew x).1 hx
      rw [visit_dist]; simp [hn, hm, hD]

/-- ループ全体: 不変条件が保たれ、終了時にはキューが空。 -/
theorem loop_spec (s : St) (hI : Inv n adj starts s) :
    Inv n adj starts (loop n adj s) ∧ (loop n adj s).q = [] := by
  rw [loop]
  split
  · rename_i h; exact ⟨hI, h⟩
  · rename_i u rest h
    exact loop_spec (visit n adj s u rest) (visit_inv s hI u rest h)
termination_by (unvisited n s.dist, s.q.length)
decreasing_by exact visit_decreases n adj s _ _ ‹_›

/-! ## 主定理 -/

/-- 結果が `some d` であることと、`d` が最短距離であることは同値。 -/
theorem bfs_some_iff (v d : Nat) :
    bfsDist n adj starts v = some d ↔ IsShortest n adj starts v d := by
  obtain ⟨hI, hq⟩ := loop_spec (init starts) (init_inv (n := n) (adj := adj) (starts := starts))
  constructor
  · exact hI.exact v d
  · intro hs
    have hne := reach_assigned hI hs.1 (by simp [hq])
    unfold bfsDist
    cases hv : (loop n adj (init starts)).dist v with
    | none => exact absurd hv hne
    | some d' =>
      have hs' := hI.exact v d' hv
      have h1 := hs.2 d' hs'.1
      have h2 := hs'.2 d hs.1
      have : d' = d := by omega
      rw [this]

/-- 結果が `none`（Haskell では `-1`）であることと、到達不能であることは同値。 -/
theorem bfs_none_iff (v : Nat) :
    bfsDist n adj starts v = none ↔ ∀ k, ¬ Walk n adj starts k v := by
  obtain ⟨hI, hq⟩ := loop_spec (init starts) (init_inv (n := n) (adj := adj) (starts := starts))
  constructor
  · intro hv k hw
    exact reach_assigned hI hw (by simp [hq]) hv
  · intro hno
    unfold bfsDist
    cases hv : (loop n adj (init starts)).dist v with
    | none => rfl
    | some d => exact absurd (hI.exact v d hv).1 (hno d)

end Proofs

/-! ## 実行例（Graph.hs の doctest と同じ入力） -/

-- >>> bfsDist (1,4) (\x -> case x of 1 -> [2]; 2 -> [3]; 3 -> [4]; _ -> []) [1] ! 4  ==>  3
#guard bfsDist 5 (fun x => match x with | 1 => [2] | 2 => [3] | 3 => [4] | _ => []) [1] 4 == some 3
-- >>> bfsDist (1,4) (\x -> []) [1] ! 4  ==>  -1
#guard bfsDist 5 (fun _ => []) [1] 4 == none
-- >>> bfsDist (1,4) (\x -> case x of 1 -> [2]; 3 -> [4]; _ -> []) [1,3] ! 4  ==>  1
#guard bfsDist 5 (fun x => match x with | 1 => [2] | 3 => [4] | _ => []) [1, 3] 4 == some 1

end BFS
