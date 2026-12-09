# Lean 4 による Graph.hs の証明

`BFS.lean` では、`src/Graph.hs` の `bfsMulti`（`bfs` は始点 1 個の場合）を純粋関数として写し、次の 2 点を証明している。

- **停止性**: メインループ `loop` を整礎再帰で定義している。測度は「範囲内の未訪問頂点数、キュー長」の辞書式順序。
- **正しさ**（任意の頂点数・任意のグラフ・任意の始点リストについて）
  - `bfs_some_iff`: 結果が `some d` ⇔ `d` が始点から `v` への最短距離
  - `bfs_none_iff`: 結果が `none`（Haskell では `-1`）⇔ `v` は到達不能

Mathlib は使わず Lean 本体だけで証明している。依存する公理は `propext` / `Classical.choice` / `Quot.sound` のみで、`sorry` は無い。

## 実行

```bash
cd lean && lean BFS.lean   # 何も出なければ証明が通っている
```

`lean-toolchain` で Lean 4.35.0 に固定している（elan が自動で使う）。

## 証明の構成

| 補題 | 内容 |
| --- | --- |
| `fold_relax` | `filterM` に当たる `foldl relax` の結果を閉じた式で特徴づける |
| `visit_decreases` | ループ 1 回で測度が減る（停止性） |
| `Inv` | 不変条件: 書いた距離は最短 / 始点は訪問済み / 処理済み頂点の隣は訪問済み / キューは「距離 D の列 ++ 距離 D+1 の列」 |
| `reach_assigned` | キュー内の距離が全て k 以上なら、長さ k の歩道で着く頂点は訪問済み（鍵） |
| `visit_inv` | ループ 1 回で `Inv` が保たれる |
| `loop_spec` | 終了時は `Inv` が成り立ち、キューは空 |

不変条件は `quint/bfs.qnt` で検査したものと同じ。

## Haskell コードとの差

- 頂点は `0..n-1` の `Nat`（Haskell は任意の `Ix`）。距離の配列は `Nat → Option Nat`、キューは `Seq` ではなく `List`。
- 始点が範囲外の場合（Haskell では `writeArray` が実行時エラーになる）は扱いを区別していない。
- 証明しているのは「Haskell と同じ手順の Lean 版」であって、Haskell のコードそのものではない。対応はファイル冒頭の表を参照。
- 計算量（O(V + E)）は証明していない。
