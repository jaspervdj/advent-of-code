import qualified AdventOfCode.Grid as G
import           AdventOfCode.Main (pureMain)
import           AdventOfCode.V2   (V2 (..))
import qualified Data.Map          as M
import           Data.Maybe        (maybeToList)
import qualified Data.Set          as S

data Tile
    = Obstruction
    | Damaged
    | Trace Trace
    deriving (Eq, Show)

data Trace
    = Vertical
    | Horizontal
    | DownRight
    | DownLeft
    | UpRight
    | UpLeft
    deriving (Bounded, Enum, Eq, Show)

parseTile :: Char -> Either String Tile
parseTile c = case c of
    '#' -> Right Obstruction
    '.' -> Right Damaged
    '|' -> Right $ Trace Vertical
    '-' -> Right $ Trace Horizontal
    'F' -> Right $ Trace DownRight
    '7' -> Right $ Trace DownLeft
    'L' -> Right $ Trace UpRight
    'J' -> Right $ Trace UpLeft
    _   -> Left $ "unknown tile: " ++ show c

renderTile :: Tile -> Char
renderTile t = case t of
    Obstruction      -> '#'
    Damaged          -> '.'
    Trace Vertical   -> '|'
    Trace Horizontal -> '-'
    Trace DownRight  -> 'F'
    Trace DownLeft   -> '7'
    Trace UpRight    -> 'L'
    Trace UpLeft     -> 'J'

traceConnections :: Trace -> [G.Dir]
traceConnections t = case t of
    Vertical   -> [G.U, G.D]
    Horizontal -> [G.L, G.R]
    DownRight  -> [G.D, G.R]
    DownLeft   -> [G.D, G.L]
    UpRight    -> [G.U, G.R]
    UpLeft     -> [G.U, G.L]

tracePrintingCost :: Trace -> Integer
tracePrintingCost t = case t of
    Vertical   -> 2
    Horizontal -> 3
    DownRight  -> 5
    DownLeft   -> 7
    UpRight    -> 11
    UpLeft     -> 13

gridPrintingCost :: G.Grid Tile -> Integer
gridPrintingCost grid = sum $ do
    (V2 x y, Trace t) <- M.toList grid
    pure $ fromIntegral (1 + y + x * 1000) * (tracePrintingCost t)

type Constraint = (G.Dir, Bool)

tileConstraints :: G.Pos -> G.Grid Tile -> [Constraint]
tileConstraints pos grid =
    [(dir, c) | dir <- [minBound .. maxBound], c <- constraints dir]
  where
    constraints d = maybeToList $ case M.lookup (G.move 1 d pos) grid of
        Nothing          -> Just False
        Just Obstruction -> Just False
        Just Damaged     -> Nothing
        Just (Trace t)   -> Just $ G.turnAround d `elem` traceConnections t

solveConstraints :: [Constraint] -> [Trace]
solveConstraints constraints = do
    filter (\t -> all (checkConstraint t) constraints) [minBound .. maxBound]
  where
    checkConstraint t (dir, False) = dir `notElem` traceConnections t
    checkConstraint t (dir, True)  = dir `elem`    traceConnections t

deduce :: G.Grid Tile -> G.Grid Tile
deduce grid0
    | null solved = grid0
    | otherwise   = deduce $ M.fromList solved <> grid0
  where
    open   = [pos | (pos, Damaged) <- M.toList grid0]
    solved = do
        pos <- open
        case solveConstraints (tileConstraints pos grid0) of
            [t] -> pure (pos, Trace t)
            _   -> []

-- | Returns true if the grid contains a closed loop of traces, that do not
-- cover the whole grid.  Such grids can be rejected early.
containsPartialClosedTrace :: G.Grid Tile -> Bool
containsPartialClosedTrace grid =
    go S.empty [pos | (pos, Trace _) <- M.toList grid]
  where
    expectedSingleLoopSize =
        length $ filter (/= Obstruction) $ map snd $ M.toList grid

    go _ [] = False
    go visited (q : qs)
        | q `S.member` visited = go visited qs
        | otherwise            = case findLoop True (S.singleton q) [q] of
            (False, loop) -> go (loop <> visited) qs
            (True,  loop) -> S.size loop /= expectedSingleLoopSize

    findLoop :: Bool -> S.Set G.Pos -> [G.Pos] -> (Bool, S.Set G.Pos)
    findLoop closed visited [] = (closed, visited)
    findLoop closed visited (q : qs) = case M.lookup q grid of
        Just Damaged -> findLoop False visited qs
        Just (Trace t) ->
            let next = filter (`S.notMember` visited) $
                    [G.move 1 d q | d <- traceConnections t] in
            findLoop closed (S.fromList next <> visited) (next ++ qs)
        other -> error $ "findLoop: internal error: " ++ show other

solve :: G.Grid Tile -> [G.Grid Tile]
solve grid0 = case open of
    _ | containsPartialClosedTrace grid1 -> []
    [] -> [grid1]
    p : _ -> do
        t <- solveConstraints (tileConstraints p grid1)
        solve $ M.insert p (Trace t) grid1
  where
    grid1 = deduce grid0
    open  = [pos | (pos, Damaged) <- M.toList grid1]

main :: IO ()
main = pureMain $ \str -> do
    grid <- traverse parseTile $ G.fromString str
    pure
        ( pure (gridPrintingCost $ deduce grid)
        , case solve grid of
            g : _ -> pure $ gridPrintingCost g
            []    -> Left $ "no solution found for grid:\n" ++
                G.toString (fmap renderTile grid)
        )
