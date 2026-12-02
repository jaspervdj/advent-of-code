import           AdventOfCode.Main (simpleMain)
import           Data.List         (sortOn)
import qualified Data.Map          as M
import           Data.Ord          (Down (..))

main :: IO ()
main = simpleMain $ \str ->
    let ids :: [Int] = map read $ lines str
        freqs = M.toList $ M.fromListWith (+) $ zip ids (repeat (1 :: Int))
        top3 = take 3 $ map fst $ sortOn (Down . snd) freqs
        bottom3 = take 3 $ map fst $ sortOn snd freqs in
    (product top3, product bottom3)
