{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE ScopedTypeVariables #-}
import           AdventOfCode.Main       (ioMain)
import qualified AdventOfCode.NanoParser as NP
import           AdventOfCode.V2         (V2 (..), (.+.))
import qualified AdventOfCode.Z3         as Z3
import           Control.Applicative     (many, (<|>))
import           Data.Foldable           (toList)
import           Data.List               (intercalate)
import           Data.List.NonEmpty      (NonEmpty (..))
import qualified Data.Map                as M
import qualified Data.Set                as S

type Identifier = NonEmpty Char

data LocationInstruction v
    = IsAt (V2 Int)
    | IsFrom (V2 Int) v
    | IsBetween v v
    deriving (Foldable, Functor, Show)

type LocationInstructions v = [(v, LocationInstruction v)]

parseLocationInstructions :: NP.Parser Char (LocationInstructions Identifier)
parseLocationInstructions = many $ (,)
    <$> parseIdentifier <* NP.spaces
    <*> parseLocationInstruction <* NP.spaces
  where
    parseIdentifier = NP.many1 NP.alpha

    parseLocationInstruction =
        (IsAt <$> (NP.string "is at " *> parsePosition)) <|>
        (IsFrom
            <$> (NP.string "is " *> parseOffset)
            <*> (NP.string " from " *> parseIdentifier)) <|>
        (IsBetween
            <$> (NP.string "is between " *> parseIdentifier)
            <*> (NP.string " and " *> parseIdentifier))
    parsePosition = V2 <$> NP.decimal <* NP.char ','<*> NP.decimal
    parseOffset = V2 <$> parseSigned <* NP.char ',' <*> parseSigned
    parseSigned =
        (NP.char '+' *> NP.decimal) <|>
        (negate <$> (NP.char '-' *> NP.decimal))

resolveLocationInstructions
    :: Ord v => LocationInstructions v -> M.Map v (V2 Int)
resolveLocationInstructions instructions = resolved
  where
    resolved = M.fromList $ fmap resolve <$> instructions
    resolve (IsAt p) = p
    resolve (IsFrom offset p) = resolved M.! p .+. offset
    resolve (IsBetween p q) = fmap (`div` 2) (resolved M.! p .+. resolved M.! q)

idX, idY :: Identifier -> Z3.Var 'Z3.RealSort
idX = Z3.mkVar . (<> "_x") . toList
idY = Z3.mkVar . (<> "_y") . toList

locationInstructionsToZ3 :: LocationInstructions Identifier -> Z3.Program
locationInstructionsToZ3 instructions =
    foldMap Z3.declareConst (foldMap instructionVars instructions) <>
    concatMap fromInstruction instructions
  where
    instructionVars
        :: (Identifier, LocationInstruction Identifier)
        -> S.Set (Z3.Var 'Z3.RealSort)
    instructionVars (p, instruction) =
        let idVars v = S.fromList [idX v, idY v] in
        idVars p <> foldMap idVars instruction

    fromInstruction
        :: (Identifier, LocationInstruction Identifier) -> Z3.Program
    fromInstruction (p, IsAt (V2 x y)) = foldMap Z3.assert
        [ Z3.var (idX p) Z3.== Z3.int x
        , Z3.var (idY p) Z3.== Z3.int y
        ]
    fromInstruction (p, IsFrom (V2 x y) q) = foldMap Z3.assert
        [ Z3.var (idX p) Z3.== Z3.var (idX q) Z3.+ Z3.int x
        , Z3.var (idY p) Z3.== Z3.var (idY q) Z3.+ Z3.int y
        ]
    fromInstruction (p, IsBetween r s) = foldMap Z3.assert
        [ Z3.var (idX p) Z3.* Z3.int 2 Z3.== Z3.var (idX r) Z3.+ Z3.var (idX s)
        , Z3.var (idY p) Z3.* Z3.int 2 Z3.== Z3.var (idY r) Z3.+ Z3.var (idY s)
        ]

main :: IO ()
main = ioMain $ \input -> do
    instructions <- either fail pure $
        NP.runParser (parseLocationInstructions <* NP.end) input
    let locations = resolveLocationInstructions instructions
        shovelLoc = locations M.! ('S' :| "HOVEL")
        prettyV2 (V2 x y) = show x ++ "," ++ show y
    part2 <- fmap (intercalate "," . take 2) $ Z3.run2 "aoc07" $
        locationInstructionsToZ3 instructions <>
        Z3.checkSat <>
        Z3.eval (Z3.toInt $ Z3.var $ idY ('X' :| [])) <>
        Z3.eval (Z3.toInt $ Z3.var $ idX ('X' :| []))
    pure (pure (prettyV2 shovelLoc), pure part2)
