import           AdventOfCode.Main       (pureMain)
import qualified AdventOfCode.NanoParser as NP
import           Control.Applicative     (many, optional, (<|>))
import           Data.List               (foldl')
import qualified Data.Set                as S
import           Debug.Trace             (trace)

data Instruction
    = Increment Integer (Maybe Conditional)
    | Decrement Integer (Maybe Conditional)
    deriving (Show)

data Conditional
    = LessThan Integer
    | GreaterThan Integer
    deriving (Show)

parseInstructions :: NP.Parser Char [Instruction]
parseInstructions = many $ parseInstruction <* NP.newline
  where
    parseInstruction = (NP.string "acc = " *>) $
        (Increment
            <$> (NP.string "acc + " *> NP.signedDecimal)
            <*> optional parseConditional) <|>
        (Decrement
            <$> (NP.signedDecimal <* NP.spaces <* NP.string "- acc")
            <*> optional parseConditional)

    parseConditional = (NP.string " if acc " *>) $
        (LessThan <$> (NP.char '<' *> NP.spaces *> NP.signedDecimal)) <|>
        (GreaterThan <$> (NP.char '>' *> NP.spaces *> NP.signedDecimal))

run :: Integer -> [Instruction] -> Integer
run = foldl' $ \acc instruction -> case instruction of
    Increment x c -> conditional acc c (acc + x)
    Decrement x c -> conditional acc c (x - acc)
  where
    conditional _   Nothing                k = k
    conditional acc (Just (LessThan x))    k = if acc < x then k else acc
    conditional acc (Just (GreaterThan x)) k = if acc > x then k else acc

backtrack :: Integer -> [Instruction] -> S.Set Integer
backtrack z instructions = foldl'
    (\accs instr ->
        trace ("at instruction " ++ show instr ++ ", options: " ++ show accs) $
        S.fromList $ concatMap (step instr) $ S.toList accs)
    (S.singleton z)
    (reverse instructions)
  where
    step (Increment x c) acc = conditional acc c $ acc - x
    step (Decrement x c) acc = conditional acc c $ negate acc + x

    conditional acc Nothing                p = [p]
    conditional acc (Just (LessThan x))    p = [acc | acc >= x] ++ [p | p < x]
    conditional acc (Just (GreaterThan x)) p = [acc | acc <= x] ++ [p | p > x]

main :: IO ()
main = pureMain $ \str -> do
    instructions <- NP.runParser (parseInstructions) str
    pure (pure (run 2026 instructions), pure (S.size (backtrack 2026 instructions)))
