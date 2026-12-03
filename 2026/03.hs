import qualified AdventOfCode.Grid.Bounded as G
import           AdventOfCode.Main         (pureMain)
import           AdventOfCode.V2           (V2 (..), (.+.))
import           Control.Monad             (guard)

data Tile = Tree | Ground
    deriving (Eq, Show)

parseTile :: Char -> Either String Tile
parseTile '#' = Right Tree
parseTile '.' = Right Ground
parseTile c   = Left $ "Unknown tile: " ++ show c

squares :: G.Grid Tile -> Int
squares grid = length $ do
    topLeft@(V2 left top) <- trees
    bottomRight@(V2 right bottom) <- trees
    guard $ left < right && top < bottom
    guard $ right - left == bottom - top
    guard $ G.lookup (V2 right top) grid == Just Tree
    guard $ G.lookup (V2 left bottom) grid == Just Tree
    pure (topLeft, bottomRight)
  where
    trees = [p | (p, Tree) <- G.toList grid]

rotatedSquares :: G.Grid Tile -> Int
rotatedSquares grid = length $ do
    topLeft <- trees
    topRight <- trees
    guard $ v2X topLeft < v2X topRight && v2Y topLeft < v2Y topRight
    let deltaX = v2X topRight - v2X topLeft
        deltaY = v2Y topRight - v2Y topLeft
        bottomLeft = topLeft .+. V2 (-deltaY) deltaX
        bottomRight = topRight .+. V2 (-deltaY) deltaX
    guard $ G.lookup bottomLeft grid == Just Tree
    guard $ G.lookup bottomRight grid == Just Tree
    pure (topLeft, bottomRight)
  where
    trees = [p | (p, Tree) <- G.toList grid]

main :: IO ()
main = pureMain $ \str -> do
    grid <- traverse parseTile =<< G.fromString str
    let part1 = squares grid
    pure (pure part1, pure (part1 + rotatedSquares grid))
