{-# LANGUAGE ScopedTypeVariables #-}
import           AdventOfCode.Main       (pureMain)
import qualified AdventOfCode.NanoParser as NP
import           AdventOfCode.V2         (V2 (..), (.+.), (.-.))
import           Control.Applicative     (many)
import           Data.Foldable           (find, toList)
import           Data.List               (foldl')
import           Data.List.NonEmpty      (NonEmpty (..))
import qualified Data.List.NonEmpty      as NonEmpty
import qualified Data.Map                as M
import           Data.Maybe              (fromMaybe, listToMaybe)
import qualified Data.Set                as S

type Manual a = [(a, NonEmpty a)]

parseManual :: NP.Parser Char (Manual Int)
parseManual = many $ (,)
    <$> NP.decimal <* NP.char '-'
    <*> NP.sepBy1 NP.decimal (NP.char ',') <* NP.newline

type Graph a = M.Map a (S.Set a)

manualToGraph :: Ord a => Manual a -> Graph a
manualToGraph =
    foldl' (\acc (x, ys) -> foldl' (flip (addEdge x)) acc ys) M.empty
  where
    addEdge x y =
        M.insertWith S.union x (S.singleton y) .
        M.insertWith S.union y (S.singleton x)

findEdge :: Ord a => Graph a -> Maybe (NonEmpty a)
findEdge graph = do
    c <- listToMaybe [c | c <- M.keys graph, numAdjacent c == 2]
    go (c :| [])
  where
    numAdjacent x = maybe 0 S.size $ M.lookup x graph

    go (x :| []) = do
        ys <- M.lookup x graph
        y <- listToMaybe $ S.toList ys
        go (y :| [x])
    go (x :| p : acc) = do
        ys <- M.lookup x graph
        y <- listToMaybe [y | y <- S.toList ys, y /= p, numAdjacent y < 4]
        let longer = y :| x : p : acc
        if numAdjacent y == 2 then Just longer else go longer

adjacentEdge
    :: forall a. Ord a => S.Set a -> Graph a -> NonEmpty a -> Maybe (NonEmpty a)
adjacentEdge alreadyRemoved graph edge = traverse pick edge
  where
    pick :: a -> Maybe a
    pick x = listToMaybe
        [ y
        | y <- maybe [] S.toList $ M.lookup x graph
        , not $ S.member y alreadyRemoved
        ]

type Square a = NonEmpty (NonEmpty a)

squareToMap :: Ord a => Square a -> M.Map a (V2 Int)
squareToMap =
    M.fromList .
    concatMap (\(y, row) -> [(v, (V2 x y)) | (x, v) <- toList row]) .
    NonEmpty.zip indices .
    fmap (NonEmpty.zip indices)
  where
    indices = NonEmpty.iterate succ (1 :: Int)

untangle :: Ord a => Graph a -> Maybe (Square a)
untangle graph = do
    e <- findEdge graph
    go (S.fromList $ toList e) (e :| [])
  where
    go alreadyRemoved (e :| acc) = case adjacentEdge alreadyRemoved graph e of
        Nothing -> Just $ e :| acc
        Just g  -> go (alreadyRemoved <> S.fromList (toList g)) (g :| e : acc)

rotateClockwise, flipVertical :: Square a -> Square a
rotateClockwise = fmap NonEmpty.reverse . NonEmpty.transpose
flipVertical    = NonEmpty.reverse

transformations :: Square a -> NonEmpty (Square a)
transformations r0 = do
    r <- r0 :| r1 : r2 : r3 : []
    r :| flipVertical r : []
  where
    r1 = rotateClockwise r0
    r2 = rotateClockwise r1
    r3 = rotateClockwise r2

main :: IO ()
main = pureMain $ \input -> do
    graph <- manualToGraph <$> NP.runParser (parseManual <* NP.end) input
    square <- maybe (Left "could not untangle") pure $ untangle graph
    let part1 =
            let middle = length square `div` 2 in
            pure $ (square NonEmpty.!! middle) NonEmpty.!! middle

        part2 = do
            let dest1  = V2 47 30
                dest2  = V2 29 59
                dest3  = V2 56 35
                wanted = 2026

                check lights = fromMaybe False $ do
                    coords1 <- M.lookup 1 lights
                    coords2 <- M.lookup 2 lights
                    coords3 <- M.lookup 3 lights
                    pure $
                        coords1 .-. coords2 == dest1 .-. dest2 &&
                        coords1 .-. coords3 == dest1 .-. dest3

            lights <- maybe (Left "no orientation found") pure $
                find check (fmap squareToMap (transformations square))

            maybe (Left "no coords found") pure $ do
                coords1 <- M.lookup 1 lights
                coords <- M.lookup wanted lights
                let (V2 x y) = (coords .-. coords1) .+. dest1
                pure (show x ++ "," ++ show y)

    pure (part1, part2)
