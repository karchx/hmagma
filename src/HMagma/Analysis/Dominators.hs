module HMagma.Analysis.Dominators where

import Control.Monad (unless)
import Control.Monad.State.Strict
import Data.Foldable (traverse_)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS

type BlockId = Int
type CFG = IM.IntMap [BlockId]

data DFSState = DFSState
    { visited :: !IS.IntSet
    , order   :: ![BlockId]
    }

reachable :: CFG -> BlockId -> IS.IntSet
reachable graph startId = go IS.empty startId
    where
        go :: IS.IntSet -> BlockId -> IS.IntSet
        go visitedN current
            | IS.member current visitedN = visitedN
            | otherwise = let visited' = IS.insert current visitedN
                              neighbors = IM.findWithDefault [] current graph 
                          in foldl' go visited' neighbors

rpo :: CFG -> BlockId -> [BlockId]
rpo graph startId = snd (rpo' (IS.empty, []) startId)
    where
        rpo' :: (IS.IntSet, [BlockId]) -> BlockId -> (IS.IntSet, [BlockId])
        rpo' (visitedN, rpoList) current
            | IS.member current visitedN = (visitedN, rpoList)
            | otherwise =   let visited' = IS.insert current visitedN
                                neighbors = IM.findWithDefault [] current graph
                                (visitFinal, rpoListFinal) = foldl' rpo' (visited', rpoList) neighbors
                            in (visitFinal, current : rpoListFinal)

rpoM :: CFG -> BlockId -> [BlockId]
rpoM graph startId = order $ execState (go startId) (DFSState IS.empty [])
    where
        go :: BlockId -> State DFSState ()
        go current = do
            isVisited <- gets (IS.member current . visited)
            unless isVisited $ do
                modify' (\s -> s { visited = IS.insert current (visited s) })
                let neighbors = IM.findWithDefault [] current graph
                traverse_ go neighbors
                modify' (\s -> s { order = current : order s })

postorderNum :: [BlockId] -> IM.IntMap Int
postorderNum rpoList = IM.fromList $ zip rpoList [n, n - 1 .. 0]
    where
        n = length rpoList - 1

dummyCFG :: CFG
dummyCFG = IM.fromList
    [ (0, [1, 2])
    , (1, [3])
    , (2, [3])
    , (3, [1, 4])
    , (4, [])
    ]