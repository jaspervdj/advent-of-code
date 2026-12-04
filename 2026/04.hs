{-# LANGUAGE LambdaCase #-}
import           AdventOfCode.Main       (pureMain)
import qualified AdventOfCode.NanoParser as NP
import           Control.Applicative     (many, (<|>))
import           Data.Traversable        (for)

data Color = R | O | Y | G | B | V deriving (Eq, Show)

parseColor :: NP.Parser Char Color
parseColor =
    (R <$ NP.char 'r') <|> (O <$ NP.char 'o') <|> (Y <$ NP.char 'y') <|>
    (G <$ NP.char 'g') <|> (B <$ NP.char 'b') <|> (V <$ NP.char 'v')

data Item = Color Color | Wildcard deriving (Show)

type Pattern = [Item]

parsePatterns :: NP.Parser Char [Pattern]
parsePatterns = many parsePattern <* NP.end
  where
    parsePattern = many parseItem <* NP.newline
    parseItem    = (Wildcard <$ NP.char '?') <|> (Color <$> parseColor)

barcode :: Pattern -> Int
barcode pattern = guess 1
  where
    guess len
        | match (take len pattern) (drop len pattern) = len
        | otherwise                                   = guess (len + 1)

    match :: Pattern -> Pattern -> Bool
    match _ [] = True
    match rep pat = case refined of
        Nothing -> False
        Just r  -> match r (drop (length rep) pat)
      where
        refined = for (zip rep pat) $ \case
            (Wildcard, Color p)  -> pure $ Color p
            (Wildcard, Wildcard) -> pure $ Wildcard
            (Color c,  Color p)  -> if c == p then pure (Color c) else Nothing
            (Color c,  Wildcard) -> pure $ Color c

main :: IO ()
main = pureMain $ \input -> do
    patterns <- NP.runParser parsePatterns input
    let part1 = sum $ map barcode patterns
        part2 = barcode $ concat patterns
    pure (pure part1, pure part2)
