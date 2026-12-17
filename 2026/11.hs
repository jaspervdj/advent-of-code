import           AdventOfCode.Main       (pureMain)
import qualified AdventOfCode.NanoParser as NP
import           Control.Applicative     (many, optional, (<|>))
import           Data.List               (foldl', sortOn)
import           Data.Maybe              (maybeToList)

data Instruction a = Instruction (Operation a) (Maybe (Conditional a))
data Operation   a = Increment a | Decrement a deriving (Show)
data Conditional a = LessThan a | GreaterThan a deriving (Show)

parseInstructions :: NP.Parser Char [Instruction Integer]
parseInstructions = many $ parseInstruction <* NP.newline
  where
    parseInstruction = (NP.string "acc = " *>) $
        Instruction <$> parseOperation <*> optional parseConditional

    parseOperation =
        (Increment <$> (NP.string "acc + " *> NP.signedDecimal)) <|>
        (Decrement <$> (NP.signedDecimal <* NP.spaces <* NP.string "- acc"))

    parseConditional = (NP.string " if acc " *>) $
        (LessThan <$> (NP.char '<' *> NP.spaces *> NP.signedDecimal)) <|>
        (GreaterThan <$> (NP.char '>' *> NP.spaces *> NP.signedDecimal))

run :: Integral a => a -> [Instruction a] -> a
run = foldl' $ \acc (Instruction operation conditional) ->
    let next = case operation of
            Increment x -> acc + x
            Decrement x -> x - acc in
    case conditional of
        Nothing                -> next
        (Just (LessThan x))    -> if acc < x then next else acc
        (Just (GreaterThan x)) -> if acc > x then next else acc

data Range a = Range {rLow :: !a, rHigh :: !a} deriving (Show)

rangeSize :: Integral a => Range a -> a
rangeSize (Range lo hi) = hi - lo + 1

-- | Splits a range into (sat, unsat) based on a conditional.
splitRange
    :: Integral a => Maybe (Conditional a) -> Range a
    -> (Maybe (Range a), Maybe (Range a))
splitRange Nothing range = (Just range, Nothing)
splitRange (Just (LessThan x)) (Range lo hi)
    | hi < x    = (Just (Range lo hi), Nothing)
    | lo >= x   = (Nothing, Just (Range lo hi))
    | otherwise = (Just (Range lo (x - 1)), Just (Range x hi))
splitRange (Just (GreaterThan x)) (Range lo hi)
    | lo > x    = (Just (Range lo hi), Nothing)
    | hi <= x   = (Nothing, Just (Range lo hi))
    | otherwise = (Just (Range (x + 1) hi), Just (Range lo x))

newtype Ranges a = Ranges {rangesToList :: [Range a]} deriving (Show)

rangesSize :: Integral a => Ranges a -> a
rangesSize = sum . map rangeSize . rangesToList

toRanges :: Integral a => [Range a] -> Ranges a
toRanges = Ranges . merge . sortOn rLow
  where
    merge [] = []
    merge [Range lo hi] = [Range lo hi]
    merge (Range lo0 hi0 : Range lo1 hi1 : t)
        | hi0 + 1 < lo1 = Range lo0 hi0 : merge (Range lo1 hi1 : t)
        | otherwise     = merge $ Range lo0 (max hi0 hi1) : t

backtrack :: Integral a => a -> [Instruction a] -> Ranges a
backtrack z instructions = foldl'
    (\accs instr -> toRanges $ concatMap (revStep instr) $ rangesToList accs)
    (toRanges [Range z z])
    (reverse instructions)
  where
    revStep (Instruction operation conditional) next@(Range lo hi) =
        let prev = case operation of
                Increment x -> Range (lo - x) (hi - x)
                Decrement x -> Range (negate hi + x) (negate lo + x) in
        maybeToList (fst (splitRange conditional prev)) ++
        maybeToList (snd (splitRange conditional next))

main :: IO ()
main = pureMain $ \str -> do
    instructions <- NP.runParser (parseInstructions) str
    pure
        ( pure (run 2026 instructions)
        , pure (rangesSize (backtrack 2026 instructions))
        )
