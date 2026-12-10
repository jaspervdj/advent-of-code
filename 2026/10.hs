import qualified AdventOfCode.AStar        as AStar
import qualified AdventOfCode.Bfs          as Bfs
import qualified AdventOfCode.Grid.Bounded as G
import           AdventOfCode.Main         (pureMain)
import           AdventOfCode.Parsing      (sections)
import           Control.Monad             (guard)
import           Data.Maybe                (maybeToList)
import qualified Data.Set                  as S

data Tile = Path | Crystal | Robot | Shelter deriving (Eq, Show)

parseTile :: Char -> Either String Tile
parseTile c = case c of
    '.' -> Right Path
    '#' -> Right Crystal
    '@' -> Right Robot
    'S' -> Right Shelter
    _   -> Left $ "unknown char: " ++ show c

robotToShelter :: G.Pos -> G.Grid Tile -> Maybe (G.Pos, Int)
robotToShelter initial grid = Bfs.goal $ Bfs.bfs Bfs.defaultOptions
    { Bfs.neighbours = \p -> do
        q <- G.neighbours p
        t <- maybeToList $ G.lookup q grid
        guard $ t /= Crystal
        pure q
    , Bfs.start = S.singleton initial
    , Bfs.find = \p -> G.lookup p grid == Just Shelter
    }

robotsToShelters :: [(G.Pos, G.Pos)] -> G.Grid Tile -> Maybe Int
robotsToShelters initial grid = fmap fst $ AStar.astar AStar.Options
    { AStar.neighbours = \robots -> do
        dir <- [minBound .. maxBound]
        pure (1, map (move dir) robots)
    , AStar.estimate = \robots ->
        maximum $ zipWith G.manhattan robots $ map snd initial
    , AStar.start = map fst initial
    , AStar.goal = map snd initial
    }
  where
    move :: G.Dir -> G.Pos -> G.Pos
    move dir robot =
        let pos = G.move 1 dir robot in
        case G.lookup pos grid of
            Just Crystal -> robot
            _            -> pos

main :: IO ()
main = pureMain $ \str -> do
    regions <- traverse G.fromString (map unlines $ sections str) >>=
        traverse (traverse parseTile)
    let part1 region = sum $ do
            (p, Robot) <- G.toList region
            (_, d) <- maybeToList $ robotToShelter p region
            pure (fromIntegral d :: Integer)
        part2 region =
            let robotsShelterPairs = do
                    (robot, Robot) <- G.toList region
                    (shelter, _) <- maybeToList $ robotToShelter robot region
                    pure (robot, shelter) in
            maybe (0 :: Integer) fromIntegral $
                robotsToShelters robotsShelterPairs region
    pure
        ( pure (product $ map part1 regions)
        , pure (product $ map part2 regions)
        )
