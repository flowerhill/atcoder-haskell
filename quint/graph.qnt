// -*- mode: Bluespec; -*-
// Graph.hs の仕様で共有する「小さなグラフ」の定義と参照実装（素朴な最短距離・到達集合）。
//
// 頂点は 0..N-1。各頂点の隣接リストは長さ L のスロットで表し、値 N は「辺なし」。
// スロットの中身を全通り選ぶことで、重複辺・自己ループ・隣接リストの順序違いを
// すべて含むグラフを生成できる（Haskell 側の getNext :: a -> [a] に相当）。
module graph {
  pure val N = 4
  pure val L = 3
  pure val V = 0.to(N - 1)
  pure val SLOTS = 0.to(L - 1)
  pure val NONE = N
  // Haskell 側の maxBound / 未到達を表す十分大きな値
  pure val INF = 1000
  pure val MAXW = 2

  // 頂点 -> スロット -> 行き先（NONE なら辺なし）
  type Adj = int -> (int -> int)
  // 頂点 -> スロット -> 重み
  type Wt = int -> (int -> int)

  // 隣接リスト（getNext v）
  pure def nbrs(adj: Adj, v: int): List[int] =
    range(0, L).foldl([], (acc, i) => {
      val t = adj.get(v).get(i)
      if (t < N) acc.append(t) else acc
    })

  // 重み付き隣接リスト（nextStates v）
  pure def wnbrs(adj: Adj, wt: Wt, v: int): List[(int, int)] =
    range(0, L).foldl([], (acc, i) => {
      val t = adj.get(v).get(i)
      if (t < N) acc.append((t, wt.get(v).get(i))) else acc
    })

  pure def hasEdge(adj: Adj, u: int, v: int): bool =
    SLOTS.exists(i => adj.get(u).get(i) == v)

  pure def elem(xs: List[int], x: int): bool =
    xs.foldl(false, (b, y) => b or y == x)

  pure def listToSet(xs: List[int]): Set[int] =
    xs.foldl(Set(), (s, y) => s.union(Set(y)))

  pure def min2(a: int, b: int): int = if (a < b) a else b

  // 参照実装: 多始点の最短距離（重みなし）。未到達は INF。
  // N 回の緩和で必ず収束する（最短路の辺数 <= N - 1）。
  pure def shortest(adj: Adj, srcs: Set[int]): int -> int =
    range(0, N).foldl(
      V.mapBy(v => if (srcs.contains(v)) 0 else INF),
      (d, _) => V.mapBy(v =>
        V.fold(d.get(v), (best, u) =>
          if (d.get(u) < INF and hasEdge(adj, u, v)) min2(best, d.get(u) + 1) else best
        )
      )
    )

  // 参照実装: 多始点の最短距離（非負重み、Bellman-Ford）。未到達は INF。
  pure def shortestW(adj: Adj, wt: Wt, srcs: Set[int]): int -> int =
    range(0, N).foldl(
      V.mapBy(v => if (srcs.contains(v)) 0 else INF),
      (d, _) => V.mapBy(v =>
        V.fold(d.get(v), (best, u) =>
          SLOTS.fold(best, (b, i) =>
            if (d.get(u) < INF and adj.get(u).get(i) == v) min2(b, d.get(u) + wt.get(u).get(i)) else b
          )
        )
      )
    )

  // 参照実装: blocked を通らずに srcs から到達できる頂点集合（srcs \ blocked を含む）。
  pure def reachAvoiding(adj: Adj, srcs: Set[int], blocked: Set[int]): Set[int] =
    range(0, N).foldl(
      srcs.exclude(blocked),
      (r, _) => r.union(V.filter(v => not(blocked.contains(v)) and r.exists(u => hasEdge(adj, u, v))))
    )

  // 生成器
  pure val ALL_ADJ: Set[Adj] = V.setOfMaps(SLOTS.setOfMaps(0.to(N)))
  pure val ALL_WT: Set[Wt] = V.setOfMaps(SLOTS.setOfMaps(0.to(MAXW)))
  // 始点リスト（長さ 0..L、重複あり）
  pure val ALL_STARTS: Set[int -> int] = SLOTS.setOfMaps(0.to(N))
  pure def slotsToList(s: int -> int): List[int] =
    range(0, L).foldl([], (acc, i) => if (s.get(i) < N) acc.append(s.get(i)) else acc)
}
