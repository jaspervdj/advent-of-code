{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE GADTs               #-}
{-# LANGUAGE ScopedTypeVariables #-}
import qualified AdventOfCode.Bfs          as Bfs
import qualified AdventOfCode.Dijkstra     as Dijkstra
import qualified AdventOfCode.Grid.Bounded as G
import           AdventOfCode.Main         (pureMain)
import qualified AdventOfCode.NanoParser   as NP
import           AdventOfCode.V2
import           Control.Applicative       (many)
import           Control.Monad             (guard, unless)
import           Data.Foldable             (for_, toList)
import           Data.List.NonEmpty        (NonEmpty (..))
import qualified Data.Map                  as M
import           Data.Maybe                (fromMaybe, listToMaybe, maybeToList)
import qualified Data.Set                  as S
import           Data.Traversable          (for)

type RoomID = Char
data Tile   = Wall | Empty deriving (Show)
data Room   = Room RoomID (G.Grid RoomID) (G.Grid Tile) deriving (Show)
type Rooms  = M.Map RoomID Room

parseRooms :: String -> Either String Rooms
parseRooms input = do
    strs <- NP.runParser (NP.many1 parseRoom <* NP.end) input
    rooms <- for strs $ \(c, r, m) ->
        Room c <$> G.fromString r <*> (G.fromString m >>= traverse tile)
    let size = case rooms of Room _ g _ :| _ -> G.gridWidth g
    for_ rooms $ \(Room c r m) -> do
        let szs = [G.gridWidth r, G.gridHeight r, G.gridWidth m, G.gridHeight m]
        unless (all (== size) szs) $ Left $ "bad size for room " ++ show c
    pure $ M.fromList $ map (\r@(Room c _ _) -> (c, r)) (toList rooms)
  where
    parseRoom :: NP.Parser Char (Char, String, String)
    parseRoom = (,,)
        <$> (NP.string "Room \"" *> NP.anyChar <* NP.string "\":" <* NP.spaces)
        <*> grid NP.alphaNum <* NP.spaces
        <*> grid (NP.satisfy "tile" (`elem` "#.")) <* NP.spaces

    grid c = unlines . fmap toList <$> many (NP.many1 c <* NP.newline)
    tile c = case c of
        '#' -> pure Wall
        '.' -> pure Empty
        _   -> Left $ "unknown tile: " ++ show c

roomSize :: Room -> Int
roomSize (Room _ _ recursive) = G.gridWidth recursive

roomEdges :: Room -> [V2 Int]
roomEdges room =
    [V2 x 0 | x <- [0 .. s - 1]] ++ [V2 x       (s - 1) | x <- [0 .. s - 1]] ++
    [V2 0 y | y <- [0 .. s - 1]] ++ [V2 (s - 1) y       | y <- [0 .. s - 1]]
  where
    s = roomSize room

data N = S N | Z deriving (Show)

data SN (n :: N) where
    SS :: SN n -> SN ('S n)
    SZ :: SN 'Z

data Idx (n :: N) where
    MundaneIdx   :: V2 Int -> Idx 'Z
    RecursiveIdx :: V2 Int -> Idx n -> Idx ('S n)

idxToList :: Idx n -> [V2 Int]
idxToList (MundaneIdx p)     = [p]
idxToList (RecursiveIdx p r) = p : idxToList r

instance Eq (Idx n)   where p == q = idxToList p == idxToList q
instance Ord (Idx n)  where compare p q = compare (idxToList p) (idxToList q)
instance Show (Idx n) where show = show . idxToList

moveIdx :: Int -> G.Dir -> Idx n -> (Bool, Idx n)
moveIdx size dir = go
  where
    go :: Idx m -> (Bool, Idx m)
    go (MundaneIdx p) = MundaneIdx <$> step p
    go (RecursiveIdx p0 r0)
        | carry = (\p1 -> RecursiveIdx p1 r1) <$> step p0
        | otherwise = (False, RecursiveIdx p0 r1)
      where
        (carry, r1) = go r0

    step (V2 x y) = case dir of
        G.U -> if y > 0 then (False, V2 x (y - 1)) else (True, V2 x (size - 1))
        G.D -> if y + 1 < size then (False, V2 x (y + 1)) else (True, V2 x 0)
        G.L -> if x > 0 then (False, V2 (x - 1) y) else (True, V2 (size - 1) y)
        G.R -> if x + 1 < size then (False, V2 (x + 1) y) else (True, V2 0 y)

type EntranceToExit n = M.Map (Idx n) [(Integer, Idx n, G.Dir)]

mundaneDistances :: Room -> EntranceToExit 'Z
mundaneDistances room@(Room _ _ mundane) = M.fromList
    [(MundaneIdx entrance, entranceToExits entrance) | entrance <- entrances]
  where
    size = roomSize room

    exitAdjacentTo p = listToMaybe $ do
        q <- G.neighbours p
        guard $ not $ q `G.member` mundane
        pure q

    entrances = do
        p <- roomEdges room
        Empty <- maybeToList $ G.lookup p mundane
        _ <- maybeToList $ exitAdjacentTo p
        pure p

    entranceToExits entrance = do
        (p, d) <- M.toList $ Bfs.distances $ Bfs.bfs Bfs.defaultOptions
            { Bfs.start = S.singleton entrance
            , Bfs.neighbours = \p -> do
                q <- G.neighbours p
                Empty <- maybeToList $ G.lookup q mundane
                pure q
            }
        guard $ p /= entrance
        dir <- [minBound .. maxBound]
        guard $ fst $ moveIdx size dir (MundaneIdx p)
        pure (fromIntegral d, MundaneIdx p, dir)

recursiveDistances
    :: forall n. (RoomID -> EntranceToExit n) -> Room -> EntranceToExit ('S n)
recursiveDistances lower room@(Room _ recursive _) = M.fromList $ do
    entrance <- entrances
    let exits = entranceToExits entrance
    guard $ not $ null exits
    pure (entrance, exits)
  where
    size = roomSize room

    entrances :: [Idx ('S n)]
    entrances = do
        roomPos <- roomEdges room
        r <- maybeToList $ G.lookup roomPos recursive
        entrance <- M.keys $ lower r
        let p = RecursiveIdx roomPos entrance
        dir <- [minBound .. maxBound]
        guard $ fst $ moveIdx size dir p
        pure p

    entranceToExits entrance = do
        (p, d) <- M.toList $ Dijkstra.distances $ Dijkstra.dijkstra
            Dijkstra.defaultOptions
                { Dijkstra.start = S.singleton entrance
                , Dijkstra.neighbours = \(RecursiveIdx p r) -> do
                    roomID <- maybeToList $ G.lookup p recursive
                    roomExits <- maybeToList $ M.lookup r (lower roomID)
                    (d, roomExit, dir) <- roomExits
                    let (carry, q) = moveIdx size dir (RecursiveIdx p roomExit)
                    pure $ if carry
                        then (d, RecursiveIdx p roomExit)
                        else (d + 1, q)
                }
        guard $ p /= entrance
        dir <- [minBound .. maxBound]
        guard $ fst $ moveIdx size dir p
        pure (d, p, dir)

expandedDistances :: Rooms -> SN n -> M.Map RoomID (EntranceToExit n)
expandedDistances rooms SZ     = mundaneDistances <$> rooms
expandedDistances rooms (SS n) =
    let lower = expandedDistances rooms n in
    recursiveDistances (\r -> fromMaybe M.empty (M.lookup r lower)) <$> rooms

main :: IO ()
main = pureMain $ \str -> do
    rooms <- parseRooms str
    let size = roomSize $ rooms M.! 'T'
        distances = expandedDistances rooms $
            SS $ SS $ SS $ SS $ SS $ SS $ SS $ SS $ SS SZ
        part1 = minimum $ do
            (p, exits) <- M.toList $ distances M.! 'T'
            guard $ fst $ moveIdx size G.L p
            (d, q, _) <- exits
            guard $ fst $ moveIdx size G.R q
            pure d

    pure (pure part1, pure "fin")
