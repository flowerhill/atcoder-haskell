// -*- mode: Bluespec; -*-
// Graph.hs の dijkstraST（遅延削除つきの多始点 Dijkstra）の仕様。
//
// ヒープは (距離, 頂点) の集合で表し、最小キーの要素を非決定的に 1 つ取り出す
// （同じキーの要素がどの順で出てくるかは Data.Heap の実装に依存しないことを確かめるため）。
// 注意: 全く同じ (d, v) の重複エントリは 1 つにまとまるが、2 個目は
// 「dist を改善しない再処理」になるだけなので結果に影響しない。
module dijkstra {
  import graph.* from "./graph"

  var adj: Adj
  var wt: Wt
  var starts: List[int]
  var dist: int -> int
  var heap: Set[(int, int)]
  // 直前に取り出したキー（取り出し順の単調性を見るため）
  var lastPop: int

  action init = {
    nondet a = ALL_ADJ.oneOf()
    nondet w = ALL_WT.oneOf()
    nondet s = ALL_STARTS.oneOf()
    val st = slotsToList(s)
    all {
      adj' = a,
      wt' = w,
      starts' = st,
      // forM_ v0s $ \v -> writeArray dist v 0
      dist' = V.mapBy(v => if (elem(st, v)) 0 else INF),
      // H.fromList $ map (H.Entry 0) v0s
      heap' = listToSet(st).map(v => (0, v)),
      lastPop' = 0,
    }
  }

  val minKey = heap.fold(INF, (m, e) => min2(m, e._1))

  action pop = all {
    heap.size() > 0,
    nondet e = heap.filter(x => x._1 == minKey).oneOf()
    val dv = e._1
    val v = e._2
    val rest = heap.exclude(Set(e))
    // garbage <- (dv >) <$> readArray dist v
    val garbage = dv > dist.get(v)
    val r = wnbrs(adj, wt, v).foldl((dist, rest), (acc, uw) => {
      val u = uw._1
      val dv2 = dv + uw._2
      if (dv2 < acc._1.get(u)) (acc._1.set(u, dv2), acc._2.union(Set((dv2, u)))) else acc
    })
    all {
      dist' = if (garbage) dist else r._1,
      heap' = if (garbage) rest else r._2,
      lastPop' = dv,
      adj' = adj, wt' = wt, starts' = starts,
    }
  }

  action finished = all {
    heap.size() == 0,
    adj' = adj, wt' = wt, starts' = starts, dist' = dist, heap' = heap, lastPop' = lastPop,
  }

  action step = any { pop, finished }

  // ---------------------------------------------------------------------------
  // 性質
  // ---------------------------------------------------------------------------

  val sd = shortestW(adj, wt, listToSet(starts))

  // dist は真の最短距離を下回らない（上からの近似）
  val neverUnder = V.forall(v => dist.get(v) >= sd.get(v))

  // ヒープ内のエントリは dist 以上（dist より小さい古いエントリは存在しない）
  val heapAboveDist = heap.forall(e => e._1 >= dist.get(e._2))

  // dist が有限なら、その値のエントリがまだヒープにあるか、既に確定済み（= 最短）
  val pendingOrFinal = V.forall(v =>
    dist.get(v) < INF implies (heap.contains((dist.get(v), v)) or dist.get(v) == sd.get(v))
  )

  // 取り出されるキーは単調非減少（非負重みの Dijkstra の核心）
  val popMonotone = heap.forall(e => e._1 >= lastPop)

  // 事後条件: ヒープが空なら dist は真の最短距離（未到達は maxBound 相当の INF）
  val postcondition = heap.size() == 0 implies V.forall(v => dist.get(v) == sd.get(v))

  val inv = and {
    neverUnder,
    heapAboveDist,
    pendingOrFinal,
    popMonotone,
    postcondition,
  }
}
