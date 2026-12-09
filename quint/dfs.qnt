// -*- mode: Bluespec; -*-
// Graph.hs の dfsReachMultiM の仕様。
// dfsReach / dfsReachMulti は「visited の初期値が全て False」の特殊ケース。
//
// 1 ステップ = スタック先頭を 1 個取り出す処理:
//   訪問済みなら捨てる。未訪問なら True にして getNext v をスタックの前に積む。
module dfs {
  import graph.* from "./graph"

  var adj: Adj
  var starts: List[int]
  // 呼び出し前に既に True だった頂点（dfsReachMultiM で visited を共有するケース）
  var visited0: Set[int]
  var visited: Set[int]
  var stack: List[int]
  // 今回新たに True にした頂点（dfsReachMultiM の戻り値）
  var acc: List[int]

  action init = {
    nondet a = ALL_ADJ.oneOf()
    nondet s = ALL_STARTS.oneOf()
    nondet v0 = V.powerset().oneOf()
    all {
      adj' = a,
      starts' = slotsToList(s),
      visited0' = v0,
      visited' = v0,
      stack' = slotsToList(s),
      acc' = [],
    }
  }

  action pop = all {
    stack.length() > 0,
    val v = stack.head()
    val st = stack.tail()
    all {
      if (visited.contains(v)) all {
        // go acc st
        visited' = visited, stack' = st, acc' = acc,
      } else all {
        // writeArray visited v True >> go (v : acc) (getNext v ++ st)
        visited' = visited.union(Set(v)),
        stack' = nbrs(adj, v).concat(st),
        acc' = [v].concat(acc),
      },
      adj' = adj, starts' = starts, visited0' = visited0,
    }
  }

  action finished = all {
    stack.length() == 0,
    adj' = adj, starts' = starts, visited0' = visited0,
    visited' = visited, stack' = stack, acc' = acc,
  }

  action step = any { pop, finished }

  // ---------------------------------------------------------------------------
  // 性質
  // ---------------------------------------------------------------------------

  // 期待される新規到達集合: visited0 を通らずに starts から到達できる頂点
  val R = reachAvoiding(adj, listToSet(starts), visited0)

  // 既存の True は消えない
  val monotone = visited0.subseteq(visited)

  // 新しく塗った頂点は全て R に含まれる（健全性）
  val sound = visited.exclude(visited0).subseteq(R)

  // スタック上の頂点は visited0 か R のどちらか
  val stackSound = stack.indices().forall(i => visited0.union(R).contains(stack[i]))

  // 新しく塗った頂点の隣接頂点は、塗られているかスタック上にある（完全性の核心）
  val frontier = visited.exclude(visited0).forall(u =>
    nbrs(adj, u).indices().forall(i => {
      val w = nbrs(adj, u)[i]
      visited.contains(w) or elem(stack, w)
    })
  )

  // 始点もまた、塗られているかスタック上にある
  val startsCovered = starts.indices().forall(i => visited.contains(starts[i]) or elem(stack, starts[i]))

  // 戻り値 acc は新規に塗った頂点ちょうど（重複なし）
  val accExact = listToSet(acc) == visited.exclude(visited0) and acc.length() == visited.exclude(visited0).size()

  // 事後条件: スタックが空なら visited = visited0 ∪ R
  val postcondition = stack.length() == 0 implies visited == visited0.union(R)

  val inv = and {
    monotone,
    sound,
    stackSound,
    frontier,
    startsCovered,
    accExact,
    postcondition,
  }
}
