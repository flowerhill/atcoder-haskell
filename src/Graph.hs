{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}

module Graph where

import Control.Monad (filterM, foldM, forM_, unless, when)
import Control.Monad.ST (ST, runST)
import Data.Array.IArray
  ( Array,
    IArray (..),
    Ix (inRange, range),
    accumArray,
    assocs,
    elems,
    listArray,
    (!),
  )
import Data.Array.ST
  ( MArray (newArray),
    STArray,
    STUArray,
    modifyArray',
    newListArray,
    readArray,
    runSTArray,
    runSTUArray,
    thaw,
    writeArray,
  )
import Data.Array.Unboxed (UArray)
import Data.Foldable (traverse_)
import Data.Foldable.Extra (toList)
import qualified Data.Heap as H
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (elemIndex, foldl', unfoldr)
import Data.List.Extra (chunksOf, maximumOn)
import Data.STRef (modifySTRef', newSTRef, readSTRef, writeSTRef)
import qualified Data.Sequence as Seq
import qualified Data.Set as S

-- =============================================================================
-- グラフ構築関数（汎用化版）
-- =============================================================================

-- | 重みなしグラフ構築（有向グラフ）。辺 (u, v) は u → v。
--
-- >>> buildG (1,3) [(1,2),(2,3)] ! 1
-- [2]
-- >>> buildG (1,3) [(1,2),(2,3)] ! 3
-- []
{-# INLINE buildG #-}
buildG :: forall a. (Ix a) => (a, a) -> [(a, a)] -> Array a [a]
buildG = accumArray (flip (:)) []

-- | 重みなしグラフ構築（無向グラフ）
--
-- >>> buildG2 (1,3) [(1,2),(2,3)] ! 2
-- [3,1]
{-# INLINE buildG2 #-}
buildG2 :: forall a. (Ix a) => (a, a) -> [(a, a)] -> Array a [a]
buildG2 bnds edges = accumArray (flip (:)) [] bnds edges'
  where
    edges' = concatMap (\(u, v) -> [(u, v), (v, u)]) edges

-- | 重みつきグラフ構築（有向グラフ）。辺 (u, v, w) は重み w の u → v。
-- 重みの型 w は頂点の型 a と独立に選べる（グリッド頂点 + Int 重み、Int 頂点 + Double 重みなど）。
--
-- >>> buildGW (1,3) [(1,2,5),(2,3,3)] ! 1
-- [(2,5)]
-- >>> buildGW ((0,0),(0,1)) [((0,0),(0,1),2.5 :: Double)] ! (0,0)
-- [((0,1),2.5)]
{-# INLINE buildGW #-}
buildGW :: forall a w. (Ix a) => (a, a) -> [(a, a, w)] -> Array a [(a, w)]
buildGW bnds edges = accumArray (flip (:)) [] bnds edges'
  where
    edges' = [(u, (v, w)) | (u, v, w) <- edges]

-- | 重みつきグラフ構築（無向グラフ）。重みの型 w は頂点の型 a と独立。
--
-- >>> buildGW2 (1,3) [(1,2,5),(2,3,3)] ! 2
-- [(3,3),(1,5)]
{-# INLINE buildGW2 #-}
buildGW2 :: forall a w. (Ix a) => (a, a) -> [(a, a, w)] -> Array a [(a, w)]
buildGW2 bnds edges = accumArray (flip (:)) [] bnds edges'
  where
    edges' = concatMap (\(u, v, w) -> [(u, (v, w)), (v, (u, w))]) edges

-- =============================================================================
-- BFS系関数（Data.Sequence版）
-- =============================================================================

-- 【INLINE ではなく INLINABLE にしている関数について】
-- runST のループ内で getNext を呼ぶ関数（bfs / bfsMulti / bfsReach / bfsReachMulti /
-- bfs01 / dfsReach / dfsReachMulti / dfsTree）は INLINE にしてはいけない。
-- 呼び出し側にループごと展開されると、GHC の state hack がループ本体を「1 回しか
-- 実行されない」とみなし、`let g = buildG2 ...; bfs bnds (g !) s` の g の定義を
-- ループ内に押し込む。その結果、頂点を取り出すたびに隣接リストを作り直して
-- O(N^2) になる（N = 10^5 の道で 10 秒超）。INLINABLE なら呼び出し側の型での
-- 特殊化は効いたまま、本体は展開されないので g が共有される。

-- | BFS 到達集合・単始点版（immutable）。
--
-- bounds が作れない頂点（盤面状態・文字列など）向け。
-- bounds があるなら bfsReach の方が速い。
--
-- >>> import qualified Data.Set as S
-- >>> S.toList $ bfsImmutable (\x -> case x of 1 -> [2,3]; 2 -> [1]; 3 -> [1]; _ -> []) 1
-- [1,2,3]
{-# INLINE bfsImmutable #-}
bfsImmutable :: forall a. (Ord a) => (a -> [a]) -> a -> S.Set a
bfsImmutable getNext start = go S.empty (Seq.singleton start)
  where
    go visited queue = case Seq.viewl queue of
      Seq.EmptyL -> visited
      curr Seq.:< rest ->
        if S.member curr visited
          then go visited rest
          else
            let visited' = S.insert curr visited
                neighbors = getNext curr
                newNodes = [n | n <- neighbors, not (S.member n visited')]
                queue' = rest Seq.>< Seq.fromList newNodes
             in go visited' queue'

-- | BFS 到達集合・複数始点版（immutable）。初期 visited を渡せる。
--
-- bounds が作れない頂点（盤面状態・文字列など）向け。
-- bounds があるなら bfsReachMulti の方が速い。
--
-- >>> import qualified Data.Set as S
-- >>> S.toList $ bfsImmutableMulti (\x -> case x of 1 -> [2]; 2 -> [1]; 3 -> [4]; 4 -> [3]; _ -> []) S.empty [1,3]
-- [1,2,3,4]
{-# INLINE bfsImmutableMulti #-}
bfsImmutableMulti :: forall a. (Ord a) => (a -> [a]) -> S.Set a -> [a] -> S.Set a
bfsImmutableMulti getNext initVisited initQueue = go initVisited (Seq.fromList initQueue)
  where
    go visited queue = case Seq.viewl queue of
      Seq.EmptyL -> visited
      curr Seq.:< rest ->
        if S.member curr visited
          then go visited rest
          else
            let visited' = S.insert curr visited
                neighbors = getNext curr
                newNodes = [n | n <- neighbors, not (S.member n visited')]
                queue' = rest Seq.>< Seq.fromList newNodes
             in go visited' queue'

-- | BFS 到達判定・単始点版（mutable）。到達した頂点が True。
--
-- >>> import Data.Array.Unboxed ((!))
-- >>> bfsReach (1,4) (\x -> case x of 1 -> [2,3]; 2 -> [1]; 3 -> [1]; _ -> []) 1 ! 3
-- True
-- >>> bfsReach (1,4) (\x -> case x of 1 -> [2,3]; 2 -> [1]; 3 -> [1]; _ -> []) 1 ! 4
-- False
{-# INLINABLE bfsReach #-}
bfsReach :: forall a. (Ix a) => (a, a) -> (a -> [a]) -> a -> UArray a Bool
bfsReach bnds getNext start = runSTUArray $ do
  visited <- newArray bnds False
  queueRef <- newSTRef (Seq.singleton start)

  let loop = do
        queue <- readSTRef queueRef
        case Seq.viewl queue of
          Seq.EmptyL -> return visited
          curr Seq.:< rest -> do
            isVisited <- readArray visited curr
            if isVisited
              then do
                writeSTRef queueRef rest
                loop
              else do
                writeArray visited curr True
                let neighbors = filter (inRange bnds) (getNext curr)
                unvisitedNeighbors <- filterM (fmap not . readArray visited) neighbors
                writeSTRef queueRef $ rest Seq.>< Seq.fromList unvisitedNeighbors
                loop
  loop

-- | BFS 到達判定・複数始点版（mutable）。到達した頂点が True。
--
-- >>> import Data.Array.Unboxed ((!))
-- >>> bfsReachMulti (1,4) (\x -> case x of 1 -> [2]; 2 -> [1]; 3 -> [4]; 4 -> [3]; _ -> []) [1,3] ! 4
-- True
-- >>> bfsReachMulti (1,4) (\x -> []) [1] ! 2
-- False
{-# INLINABLE bfsReachMulti #-}
bfsReachMulti :: forall a. (Ix a) => (a, a) -> (a -> [a]) -> [a] -> UArray a Bool
bfsReachMulti bnds getNext initNodes = runSTUArray $ do
  visited <- newArray bnds False
  queueRef <- newSTRef (Seq.fromList initNodes)

  let loop = do
        queue <- readSTRef queueRef
        case Seq.viewl queue of
          Seq.EmptyL -> return visited
          curr Seq.:< rest -> do
            isVisited <- readArray visited curr
            if isVisited
              then do
                writeSTRef queueRef rest
                loop
              else do
                writeArray visited curr True
                let neighbors = filter (inRange bnds) (getNext curr)
                unvisitedNeighbors <- filterM (fmap not . readArray visited) neighbors
                writeSTRef queueRef $ rest Seq.>< Seq.fromList unvisitedNeighbors
                loop
  loop

-- | BFS 最短距離・単始点版（mutable）。未到達は -1。
--
-- >>> import Data.Array.Unboxed ((!))
-- >>> bfs (1,4) (\x -> case x of 1 -> [2]; 2 -> [3]; 3 -> [4]; _ -> []) 1 ! 4
-- 3
-- >>> bfs (1,4) (\x -> []) 1 ! 4
-- -1
{-# INLINABLE bfs #-}
bfs :: forall a. (Ix a) => (a, a) -> (a -> [a]) -> a -> UArray a Int
bfs bnds getNext start = runSTUArray $ do
  distance <- newArray bnds (-1)
  queueRef <- newSTRef (Seq.singleton start)
  writeArray distance start 0

  let loop = do
        queue <- readSTRef queueRef
        case Seq.viewl queue of
          Seq.EmptyL -> return distance
          curr Seq.:< rest -> do
            currDist <- readArray distance curr
            let neighbors = filter (inRange bnds) (getNext curr)
            newNeighbors <-
              filterM
                ( \n -> do
                    d <- readArray distance n
                    if d == -1
                      then do
                        writeArray distance n (currDist + 1)
                        return True
                      else return False
                )
                neighbors
            writeSTRef queueRef $ rest Seq.>< Seq.fromList newNeighbors
            loop
  loop

-- | BFS 最短距離・複数始点版（mutable）。未到達は -1。
--
-- >>> import Data.Array.Unboxed ((!))
-- >>> bfsMulti (1,4) (\x -> case x of 1 -> [2]; 3 -> [4]; _ -> []) [1,3] ! 4
-- 1
{-# INLINABLE bfsMulti #-}
bfsMulti :: forall a. (Ix a) => (a, a) -> (a -> [a]) -> [a] -> UArray a Int
bfsMulti bnds getNext starts = runSTUArray $ do
  distance <- newArray bnds (-1)
  queueRef <- newSTRef (Seq.fromList starts)

  mapM_ (\start -> writeArray distance start 0) starts

  let loop = do
        queue <- readSTRef queueRef
        case Seq.viewl queue of
          Seq.EmptyL -> return distance
          curr Seq.:< rest -> do
            currDist <- readArray distance curr
            let neighbors = filter (inRange bnds) (getNext curr)
            newNeighbors <-
              filterM
                ( \n -> do
                    d <- readArray distance n
                    if d == -1
                      then do
                        writeArray distance n (currDist + 1)
                        return True
                      else return False
                )
                neighbors
            writeSTRef queueRef $ rest Seq.>< Seq.fromList newNeighbors
            loop
  loop

-- | BFS 経路復元版（各頂点に「そこまでの経路」を持たせて最短経路を復元する）。
-- start から isGoal を満たす最初の頂点までの最短経路を両端を含めて返す。
-- 到達できなければ Nothing。
-- 経路を出力する問題（迷路の手順、木の 2 点間パス、状態拡張 BFS の操作列）用。
-- 経路は逆順リストで持ち、親と末尾を共有するので 1 頂点あたり O(1)。
-- 訪問済みは STUArray Bool。O(V + E)。
--
-- >>> bfsRestorePath (1,5) (\x -> case x of 1 -> [2,3]; 2 -> [4]; 3 -> [4]; 4 -> [5]; _ -> []) 1 (== 5)
-- Just [1,2,4,5]
-- >>> bfsRestorePath (1,3) (\x -> [x + 1]) 1 (== 1)
-- Just [1]
-- >>> bfsRestorePath (1,3) (const []) 1 (== 3)
-- Nothing
-- >>> bfsRestorePath ((0,0),(1,2)) (\(r,c) -> [(r,c+1),(r+1,c)]) (0,0) (== (1,2))
-- Just [(0,0),(0,1),(0,2),(1,2)]
{-# INLINE bfsRestorePath #-}
bfsRestorePath :: forall a. (Ix a) => (a, a) -> (a -> [a]) -> a -> (a -> Bool) -> Maybe [a]
bfsRestorePath bnds getNext start isGoal = runST $ do
  visited <- newArray bnds False :: ST s (STUArray s a Bool)
  writeArray visited start True
  let visit n = do
        seen <- readArray visited n
        if seen then return False else writeArray visited n True >> return True
      -- キューの要素は (頂点, start からその頂点の手前までの経路を逆順にしたもの)
      loop [] [] = return Nothing
      loop [] nxt = loop (reverse nxt) []
      loop ((v, path) : vs) nxt
        | isGoal v = return $ Just (reverse (v : path))
        | otherwise = do
            ns <- filterM visit (filter (inRange bnds) (getNext v))
            let path' = v : path
            loop vs (reverse [(n, path') | n <- ns] ++ nxt)
  loop [(start, [])] []

-- | BFS 木の親・単始点版（mutable）。根と未到達の頂点は Nothing。
--
-- 全頂点への最短経路をまとめて復元したいとき向け（経路 1 本だけなら bfsRestorePath）。
-- pathToRoot と組み合わせて使う。有向グラフ・グリッドでも使える。
--
-- >>> import Data.Array.IArray ((!), elems)
-- >>> let par = bfsParent (1,5) (\x -> case x of 1 -> [2,3]; 2 -> [4]; 3 -> [4]; 4 -> [5]; _ -> []) 1
-- >>> elems par
-- [Nothing,Just 1,Just 1,Just 2,Just 4]
-- >>> bfsParent (1,3) (\x -> case x of 1 -> [2]; _ -> []) 1 ! 3
-- Nothing
-- >>> bfsParent ((0,0),(1,1)) (\(r,c) -> [(r,c+1),(r+1,c)]) (0,0) ! (1,1)
-- Just (0,1)
{-# INLINABLE bfsParent #-}
bfsParent :: forall a. (Ix a) => (a, a) -> (a -> [a]) -> a -> Array a (Maybe a)
bfsParent bnds getNext start = runSTArray $ do
  parent <- newArray bnds Nothing
  visited <- newArray bnds False :: ST s (STUArray s a Bool)
  writeArray visited start True
  let visit n = do
        seen <- readArray visited n
        if seen then return False else writeArray visited n True >> return True
      -- 現在の層を前から処理し、次の層は逆順に溜める
      loop [] [] = return parent
      loop [] nxt = loop (reverse nxt) []
      loop (v : vs) nxt = do
        ns <- filterM visit (filter (inRange bnds) (getNext v))
        forM_ ns $ \u -> writeArray parent u (Just v)
        loop vs (reverse ns ++ nxt)
  loop [start] []

-- | 親配列をたどって v から根までの頂点列を返す（v が先頭、根が末尾）。
-- v が未到達なら [v]。
--
-- >>> import Data.Array.IArray (listArray)
-- >>> pathToRoot (listArray (1,3) [Nothing, Just 1, Just 2]) 3
-- [3,2,1]
-- >>> pathToRoot (listArray (1,3) [Nothing, Just 1, Just 2]) 1
-- [1]
-- >>> reverse $ pathToRoot (bfsParent (1,4) (\x -> [x - 1, x + 1]) 1) 4
-- [1,2,3,4]
{-# INLINE pathToRoot #-}
pathToRoot :: (Ix a) => Array a (Maybe a) -> a -> [a]
pathToRoot par = unfoldr (fmap (\x -> (x, par ! x))) . Just

-- | 0-1 BFS
--
-- 辺の重みが 0 か 1 のみのグラフに特化。
-- コスト0は先頭、コスト1は末尾に追加して距離順を維持する。
-- 計算量: O(V + E)
--
-- 使用例:
--   let dist = bfs01 nextStates (0, maxState) [start]
--   where nextStates v = [(u, 0_or_1), ...]
{-# INLINABLE bfs01 #-}
bfs01 :: forall a. (Ix a) => (a -> [(a, Int)]) -> (a, a) -> [a] -> UArray a Int
bfs01 nextStates (lower, upper) v0s = runSTUArray $ do
  dist <- newArray (lower, upper) maxBound
  dequeRef <- newSTRef Seq.empty

  forM_ v0s $ \v -> do
    writeArray dist v 0
    modifySTRef' dequeRef (Seq.|> v)

  let loop = do
        deque <- readSTRef dequeRef
        case Seq.viewl deque of
          Seq.EmptyL -> return dist
          curr Seq.:< rest -> do
            writeSTRef dequeRef rest
            currDist <- readArray dist curr

            forM_ (nextStates curr) $ \(next, cost) -> do
              nextDist <- readArray dist next
              let newDist = currDist + cost
              when (newDist < nextDist) do
                writeArray dist next newDist
                if cost == 0
                  then modifySTRef' dequeRef (next Seq.<|) -- コスト0: 先頭に追加
                  else modifySTRef' dequeRef (Seq.|> next) -- コスト1: 末尾に追加
            loop

  loop

-- =============================================================================
-- DFS系関数（汎用化版）
-- =============================================================================

-- | DFS 到達集合・単始点版（immutable）。
--
-- bounds が作れない頂点（盤面状態・文字列など）向け。
-- bounds があるなら dfsReach の方が速い。
--
-- >>> import qualified Data.Set as S
-- >>> S.toList $ dfsImmutable (\x -> case x of 1 -> [2,3]; 2 -> []; 3 -> []; _ -> []) S.empty 1
-- [1,2,3]
{-# INLINE dfsImmutable #-}
dfsImmutable :: forall a. (Ord a) => (a -> [a]) -> S.Set a -> a -> S.Set a
dfsImmutable getNext = go
  where
    go visited start
      | S.member start visited = visited
      | otherwise = foldl' go (S.insert start visited) (getNext start)

-- | DFS 到達集合・複数始点版（immutable）。初期 visited を渡せる。
--
-- bounds が作れない頂点（盤面状態・文字列など）向け。
-- bounds があるなら dfsReachMulti の方が速い。
--
-- >>> import qualified Data.Set as S
-- >>> S.toList $ dfsImmutableMulti (\x -> case x of 1 -> [2]; 3 -> [4]; _ -> []) S.empty [1,3]
-- [1,2,3,4]
{-# INLINE dfsImmutableMulti #-}
dfsImmutableMulti :: forall a. (Ord a) => (a -> [a]) -> S.Set a -> [a] -> S.Set a
dfsImmutableMulti getNext = go
  where
    go visited [] = visited
    go visited (curr : rest)
      | S.member curr visited = go visited rest
      | otherwise = go (S.insert curr visited) (getNext curr ++ rest)

-- | DFS 到達判定・単始点版（mutable）。到達した頂点が True。
--
-- >>> import Data.Array.Unboxed ((!))
-- >>> dfsReach (1,4) (\x -> case x of 1 -> [2,3]; 2 -> []; 3 -> []; _ -> []) 1 ! 3
-- True
-- >>> dfsReach (1,4) (\x -> case x of 1 -> [2]; 2 -> []; _ -> []) 1 ! 4
-- False
{-# INLINABLE dfsReach #-}
dfsReach :: forall a. (Ix a) => (a, a) -> (a -> [a]) -> a -> UArray a Bool
dfsReach bnds getNext start = runSTUArray $ do
  visited <- newArray bnds False
  stackRef <- newSTRef [start]

  let loop = do
        stack <- readSTRef stackRef
        case stack of
          [] -> return visited
          (curr : rest) -> do
            writeSTRef stackRef rest
            isVisited <- readArray visited curr
            if isVisited
              then loop
              else do
                writeArray visited curr True
                let neighbors = filter (inRange bnds) (getNext curr)
                modifySTRef' stackRef (neighbors ++)
                loop
  loop

-- | DFS 到達判定・複数始点版（mutable）。到達した頂点が True。
--
-- >>> import Data.Array.Unboxed ((!))
-- >>> dfsReachMulti (1,4) (\x -> case x of 1 -> [2]; 3 -> [4]; _ -> []) [1,3] ! 4
-- True
-- >>> dfsReachMulti (1,4) (\x -> []) [1] ! 2
-- False
{-# INLINABLE dfsReachMulti #-}
dfsReachMulti :: forall a. (Ix a) => (a, a) -> (a -> [a]) -> [a] -> UArray a Bool
dfsReachMulti bnds getNext initNodes = runSTUArray $ do
  visited <- newArray bnds False
  stackRef <- newSTRef initNodes

  let loop = do
        stack <- readSTRef stackRef
        case stack of
          [] -> return visited
          (curr : rest) -> do
            writeSTRef stackRef rest
            isVisited <- readArray visited curr
            if isVisited
              then loop
              else do
                writeArray visited curr True
                let neighbors = filter (inRange bnds) (getNext curr)
                modifySTRef' stackRef (neighbors ++)
                loop
  loop

-- | DFS 到達判定・複数始点版（mutable, visited を呼び出し側と共有）。
--
-- 渡された visited 配列で False の頂点だけを辿り、True に塗る。
-- 既に True の頂点では探索を打ち切るので、同じ visited で何度呼んでも
-- 全呼び出しの合計が O(頂点数 + 辺数) になる（クエリごとに到達集合を広げる問題向け）。
-- 戻り値は今回新たに True にした頂点（順不同）。
--
-- >>> import Data.Array.IO (IOUArray, newArray)
-- >>> let g x = case x of 1 -> [2]; 2 -> [3]; 4 -> [3]; _ -> []
-- >>> vis <- newArray (1, 4) False :: IO (IOUArray Int Bool)
-- >>> mapM (dfsReachMultiM g vis) [[3], [1], [4], [2]]
-- [[3],[2,1],[4],[]]
{-# INLINE dfsReachMultiM #-}
dfsReachMultiM :: (MArray a Bool m, Ix i) => (i -> [i]) -> a i Bool -> [i] -> m [i]
dfsReachMultiM getNext visited = go []
  where
    go acc [] = return acc
    go acc (v : st) =
      readArray visited v >>= \seen ->
        if seen
          then go acc st
          else writeArray visited v True >> go (v : acc) (getNext v ++ st)

-- 各ノードへの経路を返す（未訪問は空リスト）
data PathNode a = PathNode a [a]

-- | DFS 木・複数始点版（mutable）。各頂点への DFS 経路を返す（未訪問は空リスト）。
--
-- >>> dfsTree (1,3) (\x -> case x of 1 -> [2,3]; _ -> []) [1] ! 2
-- [1,2]
-- >>> dfsTree (1,3) (\x -> []) [1] ! 3
-- []
{-# INLINABLE dfsTree #-}
dfsTree :: forall a. (Ix a) => (a, a) -> (a -> [a]) -> [a] -> Array a [a]
dfsTree bnds getNext initNodes = runSTArray do
  visited <- newArray bnds False :: ST s (STUArray s a Bool)
  paths <- newArray bnds [] :: ST s (STArray s a [a])
  stackRef <- newSTRef $ map (\x -> PathNode x [x]) initNodes

  let loop = do
        stack <- readSTRef stackRef
        case stack of
          [] -> return paths
          (PathNode curr currentPath : rest) -> do
            writeSTRef stackRef rest
            isVisited <- readArray visited curr
            if isVisited
              then loop
              else do
                writeArray visited curr True
                writeArray paths curr currentPath
                let neighbors = filter (inRange bnds) (getNext curr)
                let neighborPaths = map (\next -> PathNode next (currentPath ++ [next])) neighbors
                modifySTRef' stackRef (neighborPaths ++)
                loop
  loop

-- =============================================================================
-- 連結成分関数（Data.Sequence版）
-- =============================================================================

-- | 連結成分の個数（DFS版）
--
-- >>> countComponentsDFS (1,4) (\x -> case x of 1 -> [2]; 2 -> [1]; 3 -> [4]; 4 -> [3]; _ -> [])
-- 2
-- >>> countComponentsDFS (1,3) (\x -> [])
-- 3
{-# INLINE countComponentsDFS #-}
countComponentsDFS :: forall a. (Ix a) => (a, a) -> (a -> [a]) -> Int
countComponentsDFS bnds getNext = runST $ do
  visited <- newArray bnds False :: ST s (STUArray s a Bool)
  count <- newSTRef 0

  let go v = do
        seen <- readArray visited v
        unless seen $ do
          writeArray visited v True
          mapM_ go (filter (inRange bnds) (getNext v))

  forM_ (range bnds) $ \v -> do
    seen <- readArray visited v
    unless seen $ do
      modifySTRef' count (+ 1)
      go v

  readSTRef count

-- | 連結成分の個数（BFS版, Data.Sequence使用）
--
-- >>> countComponentsBFS (1,4) (\x -> case x of 1 -> [2]; 2 -> [1]; 3 -> [4]; 4 -> [3]; _ -> [])
-- 2
{-# INLINE countComponentsBFS #-}
countComponentsBFS :: forall a. (Ix a) => (a, a) -> (a -> [a]) -> Int
countComponentsBFS bnds getNext = runST $ do
  visited <- newArray bnds False :: ST s (STUArray s a Bool)
  count <- newSTRef 0

  let go startV = do
        queue <- newSTRef (Seq.singleton startV)
        writeArray visited startV True

        let loop = do
              q <- readSTRef queue
              case Seq.viewl q of
                Seq.EmptyL -> return ()
                (v Seq.:< rest) -> do
                  writeSTRef queue rest
                  neighbors <-
                    filterM
                      ( \u -> do
                          seen <- readArray visited u
                          return (not seen)
                      )
                      (filter (inRange bnds) (getNext v))
                  mapM_ (\u -> writeArray visited u True) neighbors
                  modifySTRef' queue (Seq.>< Seq.fromList neighbors)
                  loop
        loop

  forM_ (range bnds) $ \v -> do
    seen <- readArray visited v
    unless seen $ do
      modifySTRef' count (+ 1)
      go v

  readSTRef count

-- | 各連結成分の頂点リストを返す（DFS版）
--
-- >>> map length $ getComponentsDFS (1,4) (\x -> case x of 1 -> [2]; 2 -> [1]; 3 -> [4]; 4 -> [3]; _ -> [])
-- [2,2]
{-# INLINE getComponentsDFS #-}
getComponentsDFS :: forall a. (Ix a) => (a, a) -> (a -> [a]) -> [[a]]
getComponentsDFS bnds getNext = runST do
  visited <- newArray bnds False :: ST s (STUArray s a Bool)
  components <- newSTRef []

  let go v acc = do
        seen <- readArray visited v
        if not seen
          then do
            writeArray visited v True
            foldM (flip go) (v : acc) (filter (inRange bnds) (getNext v))
          else return acc

  forM_ (range bnds) $ \v -> do
    seen <- readArray visited v
    unless seen $ do
      component <- go v []
      unless (null component) $
        modifySTRef' components (component :)

  readSTRef components

-- | 各連結成分の頂点リストを返す（BFS版）
--
-- >>> map length $ getComponentsBFS (1,4) (\x -> case x of 1 -> [2]; 2 -> [1]; 3 -> [4]; 4 -> [3]; _ -> [])
-- [2,2]
{-# INLINE getComponentsBFS #-}
getComponentsBFS :: forall a. (Ix a) => (a, a) -> (a -> [a]) -> [[a]]
getComponentsBFS bnds getNext = runST $ do
  visited <- newArray bnds False :: ST s (STUArray s a Bool)
  components <- newSTRef []

  let go startV = do
        queue <- newSTRef (Seq.singleton startV)
        component <- newSTRef []
        writeArray visited startV True
        modifySTRef' component (startV :)

        let loop = do
              q <- readSTRef queue
              case Seq.viewl q of
                Seq.EmptyL -> return ()
                v Seq.:< rest -> do
                  writeSTRef queue rest
                  neighbors <-
                    filterM
                      ( \u -> do
                          seen <- readArray visited u
                          return (not seen)
                      )
                      (filter (inRange bnds) (getNext v))
                  mapM_
                    ( \u -> do
                        writeArray visited u True
                        modifySTRef' component (u :)
                    )
                    neighbors
                  modifySTRef' queue (Seq.>< Seq.fromList neighbors)
                  loop

        loop
        readSTRef component

  forM_ (range bnds) $ \v -> do
    seen <- readArray visited v
    unless seen $ do
      component <- go v
      modifySTRef' components (component :)

  readSTRef components

-- | 各連結成分のサイズリストを返す
--
-- >>> getComponentSizes (1,5) (\x -> case x of 1 -> [2]; 2 -> [1]; 3 -> [4,5]; 4 -> [3]; 5 -> [3]; _ -> [])
-- [3,2]
{-# INLINE getComponentSizes #-}
getComponentSizes :: forall a. (Ix a) => (a, a) -> (a -> [a]) -> [Int]
getComponentSizes bnds getNext = map length (getComponentsDFS bnds getNext)

-- | 最大連結成分のサイズを返す
--
-- >>> getLargestComponent (1,5) (\x -> case x of 1 -> [2]; 2 -> [1]; 3 -> [4,5]; 4 -> [3]; 5 -> [3]; _ -> [])
-- 3
{-# INLINE getLargestComponent #-}
getLargestComponent :: forall a. (Ix a) => (a, a) -> (a -> [a]) -> Int
getLargestComponent bnds getNext =
  let sizes = getComponentSizes bnds getNext
   in if null sizes then 0 else maximum sizes

-- =============================================================================
-- 特殊関数（汎用化版）
-- =============================================================================

-- | 指定ノードが属する連結成分のサイズを返す
--
-- >>> getComponentSize (1,4) (\x -> case x of 1 -> [2]; 2 -> [1]; 3 -> [4]; 4 -> [3]; _ -> []) 1
-- 2
{-# INLINE getComponentSize #-}
getComponentSize :: forall a. (Ix a) => (a, a) -> (a -> [a]) -> a -> Int
getComponentSize bnds getNext v = runST $ do
  visited <- newArray bnds False :: ST s (STUArray s a Bool)
  size <- newSTRef 0

  let go u = do
        seen <- readArray visited u
        unless seen $ do
          writeArray visited u True
          modifySTRef' size (+ 1)
          mapM_ go (filter (inRange bnds) (getNext u))

  if inRange bnds v
    then do
      go v
      readSTRef size
    else return 0

-- | 2頂点が同じ連結成分に属するか判定する
--
-- >>> isConnected (1,4) (\x -> case x of 1 -> [2]; 2 -> [1]; 3 -> [4]; 4 -> [3]; _ -> []) 1 2
-- True
-- >>> isConnected (1,4) (\x -> case x of 1 -> [2]; 2 -> [1]; 3 -> [4]; 4 -> [3]; _ -> []) 1 3
-- False
{-# INLINE isConnected #-}
isConnected :: forall a. (Ix a) => (a, a) -> (a -> [a]) -> a -> a -> Bool
isConnected bnds getNext u v
  | not (inRange bnds u) || not (inRange bnds v) = False
  | u == v = True
  | otherwise = runST $ do
      visited <- newArray bnds False :: ST s (STUArray s a Bool)
      found <- newSTRef False

      let go curr = do
            when (curr == v) $ writeSTRef found True
            seen <- readArray visited curr
            foundFlag <- readSTRef found
            when (not seen && not foundFlag) $ do
              writeArray visited curr True
              mapM_ go (filter (inRange bnds) (getNext curr))

      go u
      readSTRef found

-- =============================================================================
-- Array版（便利関数）
-- =============================================================================

-- | Array版：連結成分数（DFS）
--
-- >>> countComponentsArrayDFS (buildG2 (1,4) [(1,2),(3,4)])
-- 2
{-# INLINE countComponentsArrayDFS #-}
countComponentsArrayDFS :: forall a. (Ix a) => Array a [a] -> Int
countComponentsArrayDFS graph =
  let bnds' = bounds graph
      getNext v = graph ! v
   in countComponentsDFS bnds' getNext

-- | Array版：連結成分数（BFS）
--
-- >>> countComponentsArrayBFS (buildG2 (1,4) [(1,2),(3,4)])
-- 2
{-# INLINE countComponentsArrayBFS #-}
countComponentsArrayBFS :: forall a. (Ix a) => Array a [a] -> Int
countComponentsArrayBFS graph =
  let bnds' = bounds graph
      getNext v = graph ! v
   in countComponentsBFS bnds' getNext

-- | Array版：連結成分リスト
--
-- >>> map length $ getComponentsArray (buildG2 (1,4) [(1,2),(3,4)])
-- [2,2]
{-# INLINE getComponentsArray #-}
getComponentsArray :: forall a. (Ix a) => Array a [a] -> [[a]]
getComponentsArray graph =
  let bnds' = bounds graph
      getNext v = graph ! v
   in getComponentsDFS bnds' getNext

-- =============================================================================
-- グリッド系（汎用化版）
-- =============================================================================

-- | グリッドの構築（行リストから UArray を作る）
--
-- >>> import Data.Array.Unboxed ((!))
-- >>> buildGrid ((0,0),(1,1)) ["ab","cd"] ! (0,1)
-- 'b'
{-# INLINE buildGrid #-}
buildGrid :: (IArray UArray e, Ix i, Foldable t) => (i, i) -> t [e] -> UArray i e
buildGrid bnds lst = listArray @UArray bnds $ concat lst

-- | 4方向の隣接座標のうち bounds 内のものだけを返す（グリッドの中身は見ない）
--
-- >>> adjacents4 ((1,1),(3,3)) (1,1)
-- [(2,1),(1,2)]
-- >>> adjacents4 ((1,1),(3,3)) (2,2)
-- [(1,2),(3,2),(2,1),(2,3)]
adjacents4 :: ((Int, Int), (Int, Int)) -> (Int, Int) -> [(Int, Int)]
adjacents4 bnds (r, c) =
  filter (inRange bnds) [(r - 1, c), (r + 1, c), (r, c - 1), (r, c + 1)]

-- | グリッド上の隣接座標を取得する（4方向版）
--
-- >>> import Data.Array.Unboxed (listArray)
-- >>> let g = listArray ((0,0),(2,2)) (replicate 9 '.') :: UArray (Int,Int) Char
-- >>> getNextGrid4 g '#' (1,1)
-- [(0,1),(2,1),(1,0),(1,2)]
getNextGrid4 :: UArray (Int, Int) Char -> Char -> (Int, Int) -> [(Int, Int)]
getNextGrid4 grid wallChar (r, c) =
  let bnds' = bounds grid
      directions = [(-1, 0), (1, 0), (0, -1), (0, 1)] -- 上下左右
      neighbors = [(r + dr, c + dc) | (dr, dc) <- directions]
      validNeighbors =
        [ (nr, nc)
          | (nr, nc) <- neighbors,
            inRange bnds' (nr, nc),
            grid ! (nr, nc) /= wallChar -- 塀以外
        ]
   in validNeighbors

-- | グリッド上で2マスが4方向隣接しているか
--
-- >>> isAdj4 (1, 1) (1, 2)
-- True
-- >>> isAdj4 (1, 1) (2, 2)
-- False
-- >>> isAdj4 (1, 1) (1, 1)
-- False
isAdj4 :: (Int, Int) -> (Int, Int) -> Bool
isAdj4 (r1, c1) (r2, c2) = abs (r1 - r2) + abs (c1 - c2) == 1

-- | グリッド上で2マスが8方向隣接しているか（同一マスは False）
--
-- >>> isAdj8 (1, 1) (2, 2)
-- True
-- >>> isAdj8 (1, 1) (1, 1)
-- False
isAdj8 :: (Int, Int) -> (Int, Int) -> Bool
isAdj8 (r1, c1) (r2, c2) =
  let dr = abs (r1 - r2)
      dc = abs (c1 - c2)
   in max dr dc == 1

-- | グリッド上の隣接座標を取得する（8方向版）
--
-- >>> import Data.Array.Unboxed (listArray)
-- >>> let g = listArray ((0,0),(2,2)) (replicate 9 '.') :: UArray (Int,Int) Char
-- >>> length (getNextGrid8 g '#' (1,1))
-- 8
getNextGrid8 :: UArray (Int, Int) Char -> Char -> (Int, Int) -> [(Int, Int)]
getNextGrid8 grid wallChar (r, c) =
  let bnds' = bounds grid
      directions =
        [ (-1, -1),
          (-1, 0),
          (-1, 1), -- 左上、上、右上
          (0, -1),
          (0, 1), -- 左、右
          (1, -1),
          (1, 0),
          (1, 1) -- 左下、下、右下
        ]
      neighbors = [(r + dr, c + dc) | (dr, dc) <- directions]
      validNeighbors =
        [ (nr, nc) | (nr, nc) <- neighbors, inRange bnds' (nr, nc), grid ! (nr, nc) /= wallChar -- 境界チェック追加
        -- 塀以外
        ]
   in validNeighbors

-- | 距離の2乗がちょうど m になる移動先を列挙する（1≤座標≤n の範囲内）
--
-- >>> getNextMoves 5 2 (3,3)
-- [(2,2),(2,4),(4,2),(4,4)]
getNextMoves :: Int -> Int -> (Int, Int) -> [(Int, Int)]
getNextMoves n m (r, c) =
  [ (nr, nc)
    | dr <- [-n .. n],
      dc <- [-n .. n],
      dr * dr + dc * dc == m,
      let nr = r + dr,
      let nc = c + dc,
      inRange (1, n) nr,
      inRange (1, n) nc
  ]

-- | グリッド版: 特定文字の連結成分数（DFS）
--
-- >>> import Data.Array.Unboxed (listArray)
-- >>> let g = listArray ((0,0),(1,3)) ".#.#.#.#" :: UArray (Int,Int) Char
-- >>> countGridComponentsDFS g '.' (\_ -> [])
-- 4
{-# INLINE countGridComponentsDFS #-}
countGridComponentsDFS :: forall a. (Ix a) => UArray a Char -> Char -> (a -> [a]) -> Int
countGridComponentsDFS grid targetChar getNext = runST $ do
  let bnds' = bounds grid
  visited <- newArray bnds' False :: ST s (STUArray s a Bool)
  count <- newSTRef 0

  let targetPositions = [pos | pos <- range bnds', grid ! pos == targetChar]

  let go v = do
        seen <- readArray visited v
        unless seen $ do
          writeArray visited v True
          mapM_ go (getNext v)

  forM_ targetPositions $ \pos -> do
    seen <- readArray visited pos
    unless seen $ do
      modifySTRef' count (+ 1)
      go pos

  readSTRef count

-- | グリッド版: 特定文字の連結成分数（BFS）
--
-- >>> import Data.Array.Unboxed (listArray)
-- >>> let g = listArray ((0,0),(1,3)) ".#.#.#.#" :: UArray (Int,Int) Char
-- >>> countGridComponentsBFS g '.' (\_ -> [])
-- 4
{-# INLINE countGridComponentsBFS #-}
countGridComponentsBFS :: forall a. (Ix a) => UArray a Char -> Char -> (a -> [a]) -> Int
countGridComponentsBFS grid targetChar getNext = runST $ do
  let bnds' = bounds grid
  visited <- newArray bnds' False :: ST s (STUArray s a Bool)
  count <- newSTRef 0

  let targetPositions = [pos | pos <- range bnds', grid ! pos == targetChar]

  let go startV = do
        queue <- newSTRef (Seq.singleton startV)
        writeArray visited startV True

        let loop = do
              q <- readSTRef queue
              case Seq.viewl q of
                Seq.EmptyL -> return ()
                v Seq.:< rest -> do
                  writeSTRef queue rest
                  neighbors <-
                    filterM
                      ( \u -> do
                          seen <- readArray visited u
                          return (not seen)
                      )
                      (getNext v)
                  mapM_ (\u -> writeArray visited u True) neighbors
                  modifySTRef' queue (Seq.>< Seq.fromList neighbors)
                  loop
        loop

  forM_ targetPositions $ \pos -> do
    seen <- readArray visited pos
    unless seen $ do
      modifySTRef' count (+ 1)
      go pos

  readSTRef count

printIntGrid :: (Show e, IArray a e, Ix v) => a (v, Int) e -> IO ()
printIntGrid grid = traverse_ (putStrLn . unwords . map show) $ chunksOf w (elems grid)
  where
    ((_, w1), (_, w2)) = bounds grid
    w = w2 + 1 - w1

-- | 向きの直和型。導出した Ord / Bounded の並びは L < R < U < D。
--
-- >>> (minBound, maxBound) :: (LRUD, LRUD)
-- (L,D)
-- >>> concatMap show [U, D, L, R]
-- "UDLR"
data LRUD = L | R | U | D deriving (Show, Eq, Ord, Ix, Enum, Bounded)

lrud :: [(Integer, Integer)]
left :: (Integer, Integer)
right :: (Integer, Integer)
up :: (Integer, Integer)
down :: (Integer, Integer)
lrud@[left, right, up, down] = [(0, -1), (0, 1), (-1, 0), (1, 0)]

-- | 4 方向の (向き番号, (行の差, 列の差))。番号 0..3 = U, D, L, R。
-- 向きを状態に持たせるグリッド BFS や、移動手順の出力に使う。
-- 既存の lrud / LRUD とは並び（L, R, U, D）が異なるので混ぜないこと。
--
-- >>> dirs4
-- [(0,(-1,0)),(1,(1,0)),(2,(0,-1)),(3,(0,1))]
dirs4 :: [(Int, (Int, Int))]
dirs4 = zip [0 ..] [(-1, 0), (1, 0), (0, -1), (0, 1)]

-- | 向き番号を文字に変換する（0..3 → 'U','D','L','R'）。
--
-- >>> map dirToChar [0 .. 3]
-- "UDLR"
dirToChar :: Int -> Char
dirToChar d = "UDLR" !! d

-- | 文字を向き番号に変換する（'U','D','L','R' → 0..3）。
--
-- >>> map charToDir "UDLR"
-- [0,1,2,3]
charToDir :: Char -> Int
charToDir c = case elemIndex c "UDLR" of
  Just d -> d
  Nothing -> error $ "charToDir: unexpected char " ++ show c

-- | 4 方向の (向き, (行の差, 列の差))。dirs4 の直和型版で、並びは U, D, L, R。
-- 状態を (行, 列, LRUD) にするグリッド BFS 用。範囲は ((.., minBound), (.., maxBound)) で書き、
-- 文字への変換は show（U → "U"）。
--
-- >>> dirsLRUD
-- [(U,(-1,0)),(D,(1,0)),(L,(0,-1)),(R,(0,1))]
-- >>> concatMap (show . fst) dirsLRUD
-- "UDLR"
dirsLRUD :: [(LRUD, (Int, Int))]
dirsLRUD = [(U, (-1, 0)), (D, (1, 0)), (L, (0, -1)), (R, (0, 1))]

-- | グリッドの連結成分数（'.'の島の数を数える用途など）
--
-- >>> import Data.Array.Unboxed (listArray)
-- >>> let g = listArray ((0,0),(1,3)) ".#.#.#.#" :: UArray (Int,Int) Char
-- >>> countGridIslands g (\_ -> [])
-- 8
{-# INLINE countGridIslands #-}
countGridIslands :: forall a. (Ix a) => UArray a Char -> (a -> [a]) -> Int
countGridIslands grid getNext =
  let bnds' = bounds grid
   in countComponentsDFS bnds' getNext

-- =============================================================================
-- 強連結成分分解 (SCC) — Kosaraju のアルゴリズム
-- =============================================================================

-- | 隣接関数版: 強連結成分を求める（Kosaraju のアルゴリズム）
--
-- 1. 元のグラフで DFS し、帰りがけ順を記録
-- 2. 逆辺グラフ上で、帰りがけ順の逆順に DFS → 各連結成分が SCC
--
-- >>> sccFromAdj (1,3) (\v -> case v of 1 -> [2]; 2 -> [3]; 3 -> [1]; _ -> [])
-- [[2,3,1]]
-- >>> length $ sccFromAdj (1,3) (\v -> case v of 1 -> [2]; _ -> [])
-- 3
{-# INLINE sccFromAdj #-}
sccFromAdj :: (Int, Int) -> (Int -> [Int]) -> [[Int]]
sccFromAdj bnds getNext = runST do
  let (lo, hi) = bnds

  -- Step 1: 元グラフで DFS、帰りがけ順を求める
  visited1 <- newArray bnds False :: ST s (STUArray s Int Bool)
  orderRef <- newSTRef ([] :: [Int])

  let dfs1 v = do
        seen <- readArray visited1 v
        unless seen do
          writeArray visited1 v True
          forM_ (getNext v) $ \u ->
            when (u >= lo && u <= hi) (dfs1 u)
          modifySTRef' orderRef (v :)

  forM_ (range bnds) dfs1

  -- 逆辺グラフを構築
  let revAdj :: Array Int [Int]
      revAdj =
        accumArray
          (flip (:))
          []
          bnds
          [(u, v) | v <- range bnds, u <- getNext v, u >= lo && u <= hi]

  -- Step 2: 帰りがけ順の逆順（= orderRef そのまま）で逆辺グラフを DFS
  visited2 <- newArray bnds False :: ST s (STUArray s Int Bool)
  compsRef <- newSTRef ([] :: [[Int]])
  order <- readSTRef orderRef

  let dfs2 v compRef = do
        seen <- readArray visited2 v
        unless seen do
          writeArray visited2 v True
          modifySTRef' compRef (v :)
          forM_ (revAdj ! v) (`dfs2` compRef)

  forM_ order $ \v -> do
    seen <- readArray visited2 v
    unless seen do
      compRef <- newSTRef []
      dfs2 v compRef
      comp <- readSTRef compRef
      modifySTRef' compsRef (comp :)

  readSTRef compsRef

-- | 隣接関数版: 各 SCC のサイズ
--
-- >>> sccSizesFromAdj (1,3) (\v -> case v of 1 -> [2]; 2 -> [3]; 3 -> [1]; _ -> [])
-- [3]
{-# INLINE sccSizesFromAdj #-}
sccSizesFromAdj :: (Int, Int) -> (Int -> [Int]) -> [Int]
sccSizesFromAdj bnds getNext = map length (sccFromAdj bnds getNext)

-- | 隣接関数版: 互いに到達可能なペア数（サイズ k の SCC から k*(k-1)/2 個）
--
-- >>> sccPairCountFromAdj (1,3) (\v -> case v of 1 -> [2]; 2 -> [3]; 3 -> [1]; _ -> [])
-- 3
{-# INLINE sccPairCountFromAdj #-}
sccPairCountFromAdj :: (Int, Int) -> (Int -> [Int]) -> Integer
sccPairCountFromAdj bnds getNext =
  sum [k * (k - 1) `div` 2 | s <- sccFromAdj bnds getNext, let k = toInteger (length s)]

-- | 辺リスト [(from, to)] から強連結成分を求める（頂点は 1..n）
--
-- >>> sccG 3 [(1,2),(2,3),(3,1)]
-- [[2,3,1]]
sccG :: Int -> [(Int, Int)] -> [[Int]]
sccG n edges = sccFromAdj (1, n) (adj !)
  where
    adj :: Array Int [Int]
    adj = buildG (1, n) edges

-- | 辺リストから各 SCC のサイズ
--
-- >>> sccSizes 3 [(1,2),(2,3),(3,1)]
-- [3]
sccSizes :: Int -> [(Int, Int)] -> [Int]
sccSizes n edges = map length (sccG n edges)

-- | 辺リストから互いに到達可能なペア数
--
-- >>> sccPairCount 3 [(1,2),(2,3),(3,1)]
-- 3
sccPairCount :: Int -> [(Int, Int)] -> Integer
sccPairCount n edges = sum [k * (k - 1) `div` 2 | s <- sccG n edges, let k = toInteger (length s)]

-- | Array版: 有向グラフの強連結成分を求める
--
-- >>> length $ sccArray (buildG (1,3) [(1,2),(2,3),(3,1)])
-- 1
sccArray :: Array Int [Int] -> [[Int]]
sccArray graph = sccFromAdj (bounds graph) (graph !)

-- =============================================================================
-- 木DP系関数
-- =============================================================================

-- | 根付き木の各頂点の部分木サイズを求める（隣接関数版）
--
-- 使用例:
--   let graph = buildG2 (1, n) edges
--       sz = subtreeSizes (1, n) (graph !) 1
--   sz ! v == 頂点vを根とする部分木の頂点数
--
-- >>> import Data.Array.Unboxed ((!))
-- >>> let adj v = case v of 1 -> [2,3]; 2 -> [1]; 3 -> [1]; _ -> []
-- >>> subtreeSizes (1,3) adj 1 ! 1
-- 3
-- >>> subtreeSizes (1,3) adj 1 ! 2
-- 1
{-# INLINE subtreeSizes #-}
subtreeSizes :: (Int, Int) -> (Int -> [Int]) -> Int -> UArray Int Int
subtreeSizes bnds getNext root = runSTUArray do
  sz <- newArray bnds 1 :: ST s (STUArray s Int Int)
  visited <- newArray bnds False :: ST s (STUArray s Int Bool)
  orderRef <- newSTRef ([] :: [(Int, Int)])
  stackRef <- newSTRef [(root, -1 :: Int)]

  -- DFSで訪問順を記録
  let loop = do
        stack <- readSTRef stackRef
        case stack of
          [] -> return ()
          ((v, p) : rest) -> do
            writeSTRef stackRef rest
            vis <- readArray visited v
            unless vis do
              writeArray visited v True
              modifySTRef' orderRef ((v, p) :)
              forM_ (getNext v) $ \c ->
                when (c /= p) $ modifySTRef' stackRef ((c, v) :)
            loop
  loop

  -- 訪問順の逆順（＝帰りがけ順）で部分木サイズを集計
  order <- readSTRef orderRef
  forM_ order $ \(v, p) ->
    when (p /= -1) do
      sv <- readArray sz v
      modifyArray' sz p (+ sv)

  return sz

-- | 根付き木の各頂点の部分木サイズを求める（Array版）
--
-- >>> import Data.Array.Unboxed ((!))
-- >>> subtreeSizesArray (buildG2 (1,3) [(1,2),(1,3)]) 1 ! 1
-- 3
subtreeSizesArray :: Array Int [Int] -> Int -> UArray Int Int
subtreeSizesArray graph = subtreeSizes (bounds graph) (graph !)

-- =============================================================================
-- 木の直径
-- =============================================================================

-- | 木の直径を (辺数, (端点, 端点)) で返す
--
--   2回BFS。「任意の頂点から最も遠い頂点は必ず直径の端点になる」という木の性質を使い、
--   1回目で端点 u を確定させ、2回目に u から測った最大距離が直径そのものになる。
--   計算量: O(V + E)
--
--   長さだけ要るなら fst、端点だけなら snd で取れる。
--   直径のパスが通る頂点の個数が欲しいときは fst に +1 する。
--
--   graph は buildG2 で作った無向グラフで、かつ連結であること。
--   有向グラフや非連結なグラフを渡すと未到達の頂点が残り、
--   黙って一部だけの答えを返してしまうので error で落とす。
--
-- >>> treeDiameter (buildG2 (1,3) [(1,2),(2,3)])
-- (2,(3,1))
-- >>> fst (treeDiameter (buildG2 (1,4) [(1,2),(1,3),(1,4)]))
-- 2
-- >>> fst (treeDiameter (buildG2 (1,10) [(1,2),(1,3),(2,4),(4,5),(4,6),(3,7),(7,8),(8,9),(8,10)]))
-- 7
--
-- 頂点が1個だけの木は直径0（通る頂点は1個）:
--
-- >>> treeDiameter (buildG2 (1,1) [])
-- (0,(1,1))
treeDiameter :: Array Int [Int] -> (Int, (Int, Int))
treeDiameter graph = (d, (u, v))
  where
    bnds = bounds graph
    farthest s =
      let dist = bfs bnds (graph !) s
          unreached = length (filter (< 0) (elems dist))
       in if unreached > 0
            then
              error $
                "treeDiameter: 到達できない頂点が "
                  ++ show unreached
                  ++ " 個ある（無向グラフは buildG2 で作り、連結であること）"
            else maximumOn snd (assocs dist)
    (u, _) = farthest (fst bnds)
    (v, d) = farthest u

-- =============================================================================
-- 汎用木DP
-- =============================================================================

-- | 純粋再帰版 木DP（根のDP結果のみ返す）
--
--   graph    : 無向グラフ（木）
--   root     : 根の頂点
--   initState: 頂点 → 初期状態
--   merge    : 親の累積状態 → 子のDP結果 → 新しい親の状態
--
--   ※ チェーン状の木（深さ N）でスタック溢れの可能性あり
--     → +RTS -K1G で回避、または treeDPBFS を使う
--
-- >>> treeDFS (buildG2 (1,4) [(1,2),(1,3),(3,4)]) 1 (const 1) (+)
-- 4
{-# INLINE treeDFS #-}
treeDFS :: Array Int [Int] -> Int -> (Int -> a) -> (a -> a -> a) -> a
treeDFS graph root initState merge = go (-1) root
  where
    go p v = foldl' merge (initState v) [go v u | u <- graph ! v, u /= p]

-- | BFS逆順版 木DP（全頂点のDP結果を返す、スタック安全）
--
--   O(N) 時間・空間。チェーン状の木でも安全。
--   返り値は Array なので dp ! v で各頂点の結果を取得可能。
--
-- >>> treeDPBFS (buildG2 (1,4) [(1,2),(1,3),(3,4)]) 1 (const 1) (+) ! 1
-- 4
-- >>> treeDPBFS (buildG2 (1,4) [(1,2),(1,3),(3,4)]) 1 (const 1) (+) ! 3
-- 2
{-# INLINE treeDPBFS #-}
treeDPBFS :: Array Int [Int] -> Int -> (Int -> a) -> (a -> a -> a) -> Array Int a
treeDPBFS graph root initState merge = runSTArray do
  let bnds = bounds graph

  -- BFS で訪問順と親を記録
  parent <- newArray bnds (-1) :: ST s (STUArray s Int Int)
  visited <- newArray bnds False :: ST s (STUArray s Int Bool)
  orderRef <- newSTRef (Seq.empty :: Seq.Seq Int)
  queueRef <- newSTRef (Seq.singleton root)
  writeArray visited root True

  let bfsLoop = do
        q <- readSTRef queueRef
        case Seq.viewl q of
          Seq.EmptyL -> return ()
          v Seq.:< rest -> do
            writeSTRef queueRef rest
            modifySTRef' orderRef (Seq.|> v)
            forM_ (graph ! v) \u -> do
              seen <- readArray visited u
              unless seen do
                writeArray visited u True
                writeArray parent u v
                modifySTRef' queueRef (Seq.|> u)
            bfsLoop
  bfsLoop

  -- DP 配列を初期化
  dp <- newListArray bnds [initState v | v <- range bnds]

  -- 逆BFS順（葉 → 根）でマージ
  order <- toList <$> readSTRef orderRef
  forM_ (reverse order) \v -> do
    p <- readArray parent v
    when (p /= -1) do
      pVal <- readArray dp p
      vVal <- readArray dp v
      writeArray dp p (merge pVal vVal)
  return dp

-- =============================================================================
-- 全頂点対最短経路 (Warshall-Floyd)
-- =============================================================================

-- | 加算でオーバーフローしない擬似無限大
wfInf :: Int
wfInf = maxBound `div` 2

-- | ワーシャルフロイド法 — 全頂点対最短経路 O(V^3)
--
--   入力: d0 ! (i,j) = i→j の辺重み (辺なし: wfInf、対角: 0)
--   出力: d  ! (i,j) = i→j の最短距離
--   bounds は ((lo,lo),(hi,hi)) の正方形を想定
--
-- >>> import Data.Array.Unboxed (listArray, UArray, (!))
-- >>> let big = wfInf
-- >>> let d0 = listArray ((0,0),(2,2)) [0,3,big, big,0,1, 7,big,0] :: UArray (Int,Int) Int
-- >>> let d = warshallFloyd d0
-- >>> d ! (0,2)
-- 4
-- >>> d ! (1,0)
-- 8
warshallFloyd :: UArray (Int, Int) Int -> UArray (Int, Int) Int
warshallFloyd d0 = runSTUArray do
  d <- thaw d0
  forM_ vs \k ->
    forM_ vs \i -> do
      dik <- readArray d (i, k)
      when (dik < wfInf) $
        forM_ vs \j -> do
          dkj <- readArray d (k, j)
          when (dkj < wfInf) do
            dij <- readArray d (i, j)
            let nd = dik + dkj
            when (nd < dij) $ writeArray d (i, j) nd
  return d
  where
    ((lo, _), (hi, _)) = bounds d0
    vs = [lo .. hi]

-- =============================================================================
-- Dijkstra（重み付きグラフ単一始点最短経路）
-- =============================================================================

type Vertex = Int

type Weight = Int

type Edge = (Vertex, Weight)

type WGraph = Array Vertex [Edge]

type Node = H.Entry Int Vertex

type Queue = H.Heap Node

type Dist = IM.IntMap Int

-- | Dijkstra（immutable版・重いため主に教育用）
--
-- >>> import qualified Data.IntMap.Strict as IM
-- >>> let g = buildGW (1,3) [(1,2,5),(2,3,3)]
-- >>> IM.lookup 3 (dijkstra g 1 3)
-- Just 8
dijkstra :: WGraph -> Vertex -> Int -> Dist
dijkstra g v0 n = f (Just (start, H.empty)) IS.empty dist0
  where
    start :: Node
    start = H.Entry 0 v0

    dist0 :: Dist
    dist0 = IM.fromList $ (v0, 0) : [(k, maxBound :: Int) | k <- [2 .. n]]

    f :: Maybe (Node, Queue) -> IS.IntSet -> Dist -> Dist
    f Nothing _ dist = dist
    f (Just (H.Entry currentCost i, q)) done dist
      | IS.member i done = f (H.uncons q) done dist
      | otherwise = f (H.uncons q') done' dist'
      where
        done' = IS.insert i done
        edges = g ! i
        (q', dist') = foldl' (relax currentCost) (q, dist) edges

    relax :: Int -> (Queue, Dist) -> Edge -> (Queue, Dist)
    relax currentCost (q, dist) (v, w) = (q', dist')
      where
        cost = currentCost + w
        dist' = IM.adjust (`min` cost) v dist
        q'
          | cost < dist IM.! v = H.insert (H.Entry cost v) q
          | otherwise = q

-- | Dijkstra（mutable ST版・推奨）
--
-- >>> import qualified Data.Array.IArray as IArr
-- >>> let adj v = case v of 1 -> [(2,5),(3,10)]; 2 -> [(3,3)]; _ -> []
-- >>> (IArr.!) (dijkstraST adj (1,3) [1]) 3
-- 8
{-# INLINE dijkstraST #-}
dijkstraST :: (Ix v) => (v -> [(v, Int)]) -> (v, v) -> [v] -> UArray v Int
dijkstraST nextStates (lower, upper) v0s = runSTUArray $ do
  dist <- newArray (lower, upper) maxBound

  forM_ v0s $ \v -> do
    writeArray dist v 0

  let queue = H.fromList $ map (H.Entry 0) v0s

  aux (H.uncons queue) dist
  return dist
  where
    aux Nothing _ = return ()
    aux (Just (H.Entry dv v, queue)) dist = do
      garbage <- (dv >) <$> readArray dist v

      if garbage
        then aux (H.uncons queue) dist -- skip
        else do
          queue' <-
            foldM
              ( \q (u, w) -> do
                  du <- readArray dist u

                  let dv' = dv + w

                  if dv' < du
                    then do
                      writeArray dist u dv'
                      return $ H.insert (H.Entry dv' u) q
                    else return q
              )
              queue
              (nextStates v)

          aux (H.uncons queue') dist
