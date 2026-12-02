import           AdventOfCode.Main       (pureMain)
import qualified AdventOfCode.NanoParser as NP
import           Control.Applicative     (many, optional, (<|>))
import           Control.Monad           (guard)
import           Data.List               (foldl', sortOn)
import qualified Data.Map                as M
import           Data.Maybe              (maybeToList)
import           Data.Ord                (Down (..))

data Color = R | O | Y | G | B | V
    deriving (Bounded, Ord, Enum, Eq, Show)

numColors :: Int
numColors = length [minBound :: Color .. maxBound]

distance :: Color -> Color -> Int
distance from to
    | to > from = fromEnum to - fromEnum from
    | otherwise = numColors + fromEnum to - fromEnum from

parseColor :: NP.Parser Char Color
parseColor =
    (R <$ NP.char 'r') <|> (O <$ NP.char 'o') <|> (Y <$ NP.char 'y') <|>
    (G <$ NP.char 'g') <|> (B <$ NP.char 'b') <|> (V <$ NP.char 'v')

parseWaypoints :: NP.Parser Char [Color]
parseWaypoints = many parseColor <* optional NP.newline <* NP.end

part1 :: [Color] -> Int
part1 = fst . foldl' (\(!d, !p) q -> (d + distance p q, q)) (0, R)

part2 :: [Color] -> Int
part2 = go 0 R . M.fromListWith (+) . flip zip (repeat (1 :: Int))
  where
    go :: Int -> Color -> M.Map Color Int -> Int
    go !d p waypoints = case options of
        []    -> d
        c : _ -> go (d + distance p c) c (M.update (Just . pred) c waypoints)
      where
        options = sortOn (Down . (p `distance`)) $ do
            c <- [minBound .. maxBound]
            remaining <- maybeToList $ M.lookup c waypoints
            guard $ remaining > 0
            pure c

main :: IO ()
main = pureMain $ \input -> do
    waypoints <- NP.runParser parseWaypoints input
    pure (pure (part1 waypoints), pure (part2 waypoints))
