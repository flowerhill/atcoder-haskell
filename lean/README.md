# Lean 4 による Graph.hs の証明

`src/Graph.hs` の探索関数を純粋関数として写し、停止性と正しさを証明している。
どの定理も、頂点数・グラフ・始点リストの大きさに制限なく成り立つ。

| ファイル | Haskell 側 | 主定理 |
| --- | --- | --- |
| `BFS.lean` | `bfsMulti`（`bfs` は始点 1 個の場合） | `bfs_some_iff`: 結果が `some d` ⇔ `d` が最短距離 / `bfs_none_iff`: 結果が `none`（Haskell では `-1`）⇔ 到達不能 |
| `DFS.lean` | `dfsReachMultiM`（`dfsReach` / `dfsReachMulti` は visited の初期値が全部 False の場合） | `dfs_visited_iff`: 終了後の visited = 元の visited ∪ 到達集合 / `dfs_new_iff`・`dfs_new_nodup`: 戻り値は新たに到達した頂点ちょうどで重複なし / `dfsReach_iff`: True ⇔ 到達可能 |

停止性はどちらも、メインループ `loop` を整礎再帰で定義することで示している。測度は「範囲内の未訪問頂点数、キュー（スタック）長」の辞書式順序。

Mathlib は使わず Lean 本体だけで証明している。`sorry` は無く、依存する公理は `propext` / `Classical.choice` / `Quot.sound` のみ（DFS は `Classical.choice` も使わない）。

## 実行

```bash
cd lean && lean BFS.lean && lean DFS.lean   # 何も出なければ証明が通っている
```

`lean-toolchain` で Lean 4.35.0 に固定している（devShell の elan が自動で使う）。
ファイルは独立していて、`countP` まわりの小さな補題は両方に同じものを置いている。

## BFS の証明の構成

| 補題 | 内容 |
| --- | --- |
| `fold_relax` | `filterM` に当たる `foldl relax` の結果を閉じた式で特徴づける |
| `visit_decreases` | ループ 1 回で測度が減る（停止性） |
| `Inv` | 不変条件: 書いた距離は最短 / 始点は訪問済み / 処理済み頂点の隣は訪問済み / キューは「距離 D の列 ++ 距離 D+1 の列」 |
| `reach_assigned` | キュー内の距離が全て k 以上なら、長さ k の歩道で着く頂点は訪問済み（鍵） |
| `visit_inv` | ループ 1 回で `Inv` が保たれる |
| `loop_spec` | 終了時は `Inv` が成り立ち、キューは空 |

## DFS の証明の構成

| 補題 | 内容 |
| --- | --- |
| `Reach` | 「元の visited で False の頂点だけを通って始点から着ける」の帰納的定義 |
| `visitNew_decreases` / `skip_decreases` | 未訪問頂点の訪問で未訪問数が減り、読み飛ばしでスタックが縮む（停止性） |
| `Inv` | 不変条件: 元の True は消えない / True は元から True か到達可能 / スタック上の頂点は到達可能 / 新しく塗った頂点の隣は塗られているかスタック上 / 始点は塗られているかスタック上 / acc は新しく塗った頂点ちょうどで重複なし |
| `visitNew_inv` / `skip_inv` | ループ 1 回の 2 つの分岐それぞれで `Inv` が保たれる |
| `complete` | スタックが空なら、到達可能な頂点は全て塗られている |

どちらの不変条件も、`quint/bfs.qnt`・`quint/dfs.qnt` で検査したものと同じ。

## Haskell コードとの差

- 頂点は `0..n-1` の `Nat`（Haskell は任意の `Ix`）。配列は関数（`Nat → Option Nat` / `Nat → Bool`）、キューは `Seq` ではなく `List`。
- 範囲外の頂点（Haskell では `readArray` / `writeArray` が実行時エラー）: BFS は区別せず、DFS は読み飛ばす。定理は範囲内の頂点についてのもの。
- 証明しているのは「Haskell と同じ手順の Lean 版」であって、Haskell のコードそのものではない。対応は各ファイル冒頭の表を参照。
- 計算量（O(V + E)、DFS で visited を共有したときの合計計算量）は証明していない。
