import qualified AdventOfCode.Bfs        as Bfs
import           AdventOfCode.Main       (pureMain)
import qualified AdventOfCode.NanoParser as NP
import           Control.Applicative     (optional, (<|>))
import           Data.Char               (intToDigit)
import qualified Data.Set                as S
import           Numeric                 (showIntAtBase)

data Button
    = Append Int
    | Multiply Int
    | Divide Int
    | Replace Char Char
    | Octal
    | Backspace
    deriving (Show)

parseButton :: NP.Parser Char Button
parseButton = NP.char '[' *> body <* NP.char ']'
  where
    body =
        (Replace <$> NP.digit <*> (NP.string "->" *> NP.digit)) <|>
        (Append <$> NP.decimal) <|>
        (Multiply <$> (NP.char '*' *> NP.decimal)) <|>
        (Divide <$> (NP.char '/' *> NP.decimal)) <|>
        (Octal <$ NP.string "oct") <|>
        (Backspace <$ NP.string "bksp")

parseButtons :: NP.Parser Char [Button]
parseButtons =
    NP.sepBy parseButton (NP.char ' ') <* optional NP.newline <* NP.end

pushButton :: Button -> Integer -> Integer
pushButton (Append x) n    = n * 10 + fromIntegral x
pushButton (Multiply x) n  = n * fromIntegral x
pushButton (Divide x) n    = n `div` fromIntegral x
pushButton (Replace x y) n = read $ map (\c -> if c == x then y else c) $ show n
pushButton Octal n         = read $ showIntAtBase 8 intToDigit n ""
pushButton Backspace n     = n `div` 10

main :: IO ()
main = pureMain $ \input -> do
    buttons <- NP.runParser parseButtons input
    let part1 = sum $ Bfs.reachable $ Bfs.bfs Bfs.defaultOptions
            { Bfs.limit      = Just 3
            , Bfs.start      = S.singleton 0
            , Bfs.neighbours = \n -> [pushButton b n | b <- buttons]
            }
    let part2 = sum $ Bfs.reachable $ Bfs.bfs Bfs.defaultOptions
            { Bfs.start      = S.singleton 0
            , Bfs.neighbours = \n ->
                [n' | b <- buttons, let n' = pushButton b n, n' < 10000]
            }
    pure (pure part1, pure part2)
