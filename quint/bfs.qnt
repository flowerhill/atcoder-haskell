// -*- mode: Bluespec; -*-
// Graph.hs の bfsMulti（bfs は始点 1 個の特殊ケース）の仕様。
//
// Haskell 実装の 1 ループ（キュー先頭を取り出し、未訪問の隣接頂点に距離を書いて
// filterM の順序どおりキュー末尾へ足す）を 1 ステップとしてモデル化している。
// グラフと始点リストは init で非決定的に選ぶので、全ての小さなグラフが対象になる。
module bfs {
  import graph.* from "./graph"

  var adj: Adj
  var starts: List[int]
  var dist: int -> int
  var queue: List[int]
  var steps: int

  action init = {
    nondet a = ALL_ADJ.oneOf()
    nondet s = ALL_STARTS.oneOf()
    val st = slotsToList(s)
    all {
      adj' = a,
      starts' = st,
      // mapM_ (\start -> writeArray distance start 0) starts
      dist' = V.mapBy(v => if (elem(st, v)) 0 else -1),
      queue' = st,
      steps' = 0,
    }
  }

  // curr Seq.:< rest -> ...
  action visit = all {
    queue.length() > 0,
    val curr = queue.head()
    val cd = dist.get(curr)
    // filterM: 距離 -1 の隣接頂点に cd + 1 を書き、その頂点を newNeighbors に残す
    val r = nbrs(adj, curr).foldl((dist, []), (acc, n) =>
      if (acc._1.get(n) == -1) (acc._1.set(n, cd + 1), acc._2.append(n)) else acc
    )
    all {
      dist' = r._1,
      queue' = queue.tail().concat(r._2),
      steps' = steps + 1,
      adj' = adj,
      starts' = starts,
    }
  }

  // Seq.EmptyL -> return distance（終了後は状態を保つ）
  action finished = all {
    queue.length() == 0,
    adj' = adj, starts' = starts, dist' = dist, queue' = queue, steps' = steps,
  }

  action step = any { visit, finished }

  // ---------------------------------------------------------------------------
  // 性質
  // ---------------------------------------------------------------------------

  val sd = shortest(adj, listToSet(starts))

  // 書き込まれた距離は常に真の最短距離に等しい（BFS の核心）
  val distExact = V.forall(v => dist.get(v) != -1 implies dist.get(v) == sd.get(v))

  // キュー内の頂点は全て距離が確定済み
  val queueAssigned = queue.indices().forall(i => dist.get(queue[i]) != -1)

  // キューの距離は単調非減少で、先頭と末尾の差は 1 以下
  val queueMonotone =
    queue.indices().forall(i => queue.indices().forall(j =>
      i <= j implies (dist.get(queue[i]) <= dist.get(queue[j])
                      and dist.get(queue[j]) <= dist.get(queue[i]) + 1)
    ))

  // 停止性の上界: 各頂点は高々 1 回しか（始点以外で）キューに入らない
  val stepsBounded = steps <= starts.length() + N

  // 事後条件: キューが空なら、到達可能な頂点は最短距離、それ以外は -1
  val postcondition = queue.length() == 0 implies
    V.forall(v => if (sd.get(v) == INF) dist.get(v) == -1 else dist.get(v) == sd.get(v))

  val inv = and {
    distExact,
    queueAssigned,
    queueMonotone,
    stepsBounded,
    postcondition,
  }
}
