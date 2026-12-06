{-# LANGUAGE ScopedTypeVariables #-}
import           AdventOfCode.Main       (pureMain)
import qualified AdventOfCode.NanoParser as NP
import           Control.Applicative     (many)
import           Data.Foldable           (toList)
import           Data.List               (foldl')
import           Data.List.NonEmpty      (NonEmpty (..))
import qualified Data.List.NonEmpty      as NonEmpty
import qualified Data.Map                as M
import           Data.Maybe              (listToMaybe)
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

untangle :: Ord a => Graph a -> Maybe (NonEmpty (NonEmpty a))
untangle graph = do
    e <- findEdge graph
    go (S.fromList $ toList e) (e :| [])
  where
    go alreadyRemoved (e :| acc) = case adjacentEdge alreadyRemoved graph e of
        Nothing -> Just $ e :| acc
        Just g  -> go (alreadyRemoved <> S.fromList (toList g)) (g :| e : acc)

main :: IO ()
main = pureMain $ \input -> do
    graph <- manualToGraph <$> NP.runParser (parseManual <* NP.end) input
    square <- maybe (Left "could not untangle") pure $ untangle graph
    let part1 =
            let middle = length square `div` 2 in
            pure $ (square NonEmpty.!! middle) NonEmpty.!! middle
    pure (part1, pure "todo")
