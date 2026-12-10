{-# LANGUAGE RecordWildCards #-}
module AdventOfCode.AStar
    ( Options (..)
    , astar
    ) where

import qualified AdventOfCode.PriorityQueue as PQ
import           Control.Monad              (guard)
import qualified Data.List                  as L
import qualified Data.Map                   as Map

data Options v = Options
    { neighbours :: !(v -> [(Int, v)])
    , estimate   :: !(v -> Int)
    , start      :: !v
    , goal       :: !v
    }

astar :: Ord v => Options v -> Maybe (Int, [v])
astar Options {..} =
    go (PQ.singleton (estimate start) (start, [])) (Map.singleton start 0)
  where
    go fringe0 gscore = case PQ.pop fringe0 of
        Nothing -> Nothing
        Just (_, (current, path), fringe1)
            | current == goal -> Just (cdist, reverse path)
            | otherwise ->
                let interesting = do
                        (d, neighbour) <- neighbours current
                        let tentative = cdist + d
                        guard $ case Map.lookup neighbour gscore of
                            Nothing   -> True
                            Just dist -> tentative < dist
                        pure (tentative, neighbour) in
            go
                (L.foldl'
                    (\acc (d, v) -> PQ.push (d + estimate v) (v, v : path) acc)
                    fringe1 interesting)
                (L.foldl'
                    (\acc (d, v) -> Map.insert v d acc)
                    gscore interesting)
          where
            cdist = case Map.lookup current gscore of
                Nothing -> error "astar: missing gscore"
                Just s  -> s
