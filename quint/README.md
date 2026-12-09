# Quint による Graph.hs の検証

`src/Graph.hs` の探索アルゴリズムを [Quint](https://quint-lang.org/) で状態機械としてモデル化し、
不変条件と事後条件を検査する。

このディレクトリは `template.json` の `static` に含めていないので、`acc new` で各タスクにはコピーされない。

## 実行

```bash
./quint/check.sh            # 全仕様（シミュレータ, 20000 サンプル × 20 ステップ）
./quint/check.sh dijkstra   # 1 つだけ
SAMPLES=200000 ./quint/check.sh
```

`quint` が PATH に無ければ、nixpkgs をリビジョン固定して `nix shell` 経由で quint を使う（flake の nixpkgs 25.05 には quint が無いため）。

## 対象と検査する性質

| 仕様 | Haskell 側 | 主な性質 |
| --- | --- | --- |
| `bfs.qnt` | `bfsMulti`（`bfs` は始点 1 個の場合） | 書き込んだ距離は常に真の最短距離 / キューの距離は単調で幅 1 以内 / ステップ数 ≤ 始点数 + N / 終了時: 到達可能なら最短距離、それ以外は -1 |
| `dfs.qnt` | `dfsReachMultiM`（`dfsReach` / `dfsReachMulti` は visited の初期値が全部 False の場合） | 既存の True は消えない / 新しく塗るのは「既訪問を通らずに到達できる頂点」だけ / 塗った頂点の隣接頂点は塗られているかスタック上にある / 戻り値は新しく塗った頂点ちょうど / 終了時: visited = 初期値 ∪ 到達集合 |
| `dijkstra.qnt` | `dijkstraST` | dist は最短距離を下回らない / ヒープに dist 未満のエントリは無い / 取り出すキーは単調非減少 / 終了時: dist = 最短距離（未到達は INF） |

正解は `graph.qnt` にある素朴な参照実装（N 回の緩和で求める最短距離と到達集合）と比べている。

## モデル化の方針と限界

- 頂点は 4 個、各頂点の隣接リストは最大 3 本。行き先を全通り選ぶので、重複辺・自己ループ・隣接リストの順序違いも含まれる。始点リストも長さ 0〜3 で重複を許す。Dijkstra の重みは 0〜2。
- Haskell のループ 1 回を 1 ステップとしている。`filterM` の順序や `neighbors ++ stack` の積み方は実装どおり。
- `quint run` はランダムシミュレーションなので、網羅的な証明ではない。`quint verify`（Apalache）を使えば、ステップ数を区切ったうえで全状態を記号的に検査できる。ただし Java 17 以上が必要で、時間もかかる（`quint verify quint/dfs.qnt --invariant=inv --max-steps=4` は全グラフについて違反なしで、約 3.5 分）。
- Haskell コードから自動で抽出したモデルではない。仕様と実装の対応は手で保っているので、Graph.hs を変えたら対応する `.qnt` も更新する。
- 検査していない点: `inRange` による範囲外の頂点の除外（モデルでは常に範囲内）、`Int` のオーバーフロー、ヒープ内の完全に同じ重複エントリ（集合で表しているため 1 つにまとまる。結果には影響しない）。

## 不変条件が効いていることの確認（ミューテーション）

わざとバグを入れたコピーで実行すると、次のように違反が見つかる:

- BFS でキューをスタックにする → `distExact` / `queueMonotone` / `postcondition` が違反
- DFS で隣接頂点を 1 個しか積まない → `frontier` / `postcondition` が違反
- Dijkstra で最小キー以外も取り出せるようにする → `popMonotone` だけが違反。`postcondition` は成り立ったまま（遅延削除つきなので、取り出す順番がずれても最終的な距離は正しい。ただし計算量の保証はなくなる）
