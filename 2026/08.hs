import           AdventOfCode.BinarySearch (lowerBound)
import           AdventOfCode.Main         (pureMain)
import qualified AdventOfCode.NanoParser   as NP
import           Control.Applicative       (many)
import           Control.Monad             (guard)

data Parameters = Parameters
    { pSeed   :: String
    , pStart  :: Int
    , pLength :: Int
    } deriving (Show)

parseParameters :: NP.Parser Char Parameters
parseParameters = Parameters
    <$> (NP.string "Seed: " *> many NP.alpha <* NP.newline)
    <*> (NP.string "Password start: " *> NP.decimal <* NP.newline)
    <*> (NP.string "Password length: " *> NP.decimal <* NP.newline)

passwordCharAtPosition :: Parameters -> Integer -> Char
passwordCharAtPosition params pos
    | sourcePos <= initialLen = pSeed params !! (fromIntegral $ sourcePos - 1)
    | otherwise               = passwordCharAtPosition params sourcePos
  where
    initialLen = fromIntegral $ length $ pSeed params

    (step, len) = lowerBound $ \n -> do
        let l = fromIntegral initialLen + (n * (n + 1) `div` 2)
        guard $ l >= pos
        pure (n, l)

    sourcePos = step + (len - pos)

main :: IO ()
main = pureMain $ \input -> do
    params <- NP.runParser (parseParameters) input
    let charIndices = do
            i <- [0 .. pLength params - 1]
            pure $ fromIntegral (pStart params + i)

        part1 = map (passwordCharAtPosition params) charIndices
        part2 = map (passwordCharAtPosition params) $
            map (+ 100000000000000) charIndices

    pure (pure part1, pure part2)
