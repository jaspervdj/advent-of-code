{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE GADTs               #-}
{-# LANGUAGE ScopedTypeVariables #-}
import qualified AdventOfCode.Bfs        as Bfs
import qualified AdventOfCode.Dijkstra   as Dijkstra
import qualified AdventOfCode.Grid       as G
import           AdventOfCode.Main       (pureMain)
import qualified AdventOfCode.NanoParser as NP
import           AdventOfCode.V2
import qualified AdventOfCode.V2.Box     as Box
import           Control.Applicative     (many)
import           Control.Monad           (guard)
import qualified Data.Map                as M
import           Data.Maybe              (fromMaybe, listToMaybe, maybeToList)
import qualified Data.Set                as S

type RoomID = Char
data Tile   = Wall | Empty deriving (Show)
data Room   = Room RoomID (G.Grid RoomID) (G.Grid Tile) deriving (Show)
type Rooms  = M.Map RoomID Room

parseRooms :: NP.Parser Char Rooms
parseRooms = M.fromList . map (\r@(Room c _ _) -> (c, r)) <$> many parseRoom
  where
    parseRoom = Room
        <$> (NP.string "Room \"" *> NP.anyChar <* NP.string "\":" <* NP.spaces)
        <*> grid NP.alphaNum
        <*> (fmap tile <$> grid (NP.satisfy "tile" (`elem` "#.")))

    grid c = G.fromString . unlines <$> many (many c <* NP.newline) <* NP.spaces
    tile c = case c of
        '#' -> Wall
        '.' -> Empty
        _   -> error $ "unknown tile: " ++ show c

roomSize :: Room -> Int
roomSize (Room _ _ recursive) = maybe 0 Box.width $ G.box recursive

data N = S N | Z deriving (Show)

data RecIdx (n :: N) where
    MundaneIdx   :: V2 Int             -> RecIdx 'Z
    RecursiveIdx :: V2 Int -> RecIdx n -> RecIdx ('S n)

instance Show (RecIdx n) where
    show (MundaneIdx p)     = "MundaneIdx " ++ show p
    show (RecursiveIdx p r) = "RecursiveIdx " ++ show p ++ " (" ++ show r ++ ")"

recIdxToList :: RecIdx n -> [V2 Int]
recIdxToList (MundaneIdx p)     = [p]
recIdxToList (RecursiveIdx p r) = p : recIdxToList r

instance Eq (RecIdx n) where
    p == q = recIdxToList p == recIdxToList q

instance Ord (RecIdx n) where
    compare p q = compare (recIdxToList p) (recIdxToList q)

moveRecIdx :: Int -> G.Dir -> RecIdx n -> (Bool, RecIdx n)
moveRecIdx size dir = go
  where
    go :: RecIdx m -> (Bool, RecIdx m)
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

type EntranceToExit n = M.Map (RecIdx n) [(Int, RecIdx n, G.Dir)]

mundaneDistances :: Room -> EntranceToExit 'Z
mundaneDistances (Room _ _ mundane) = M.fromList $ do
    entrance <- entrances
    let exits = do
            (p, d) <- M.toList $ Bfs.distances $ Bfs.bfs Bfs.defaultOptions
                { Bfs.start = S.singleton entrance
                , Bfs.neighbours = \p -> do
                    q <- G.neighbours p
                    Empty <- maybeToList $ M.lookup q mundane
                    pure q
                }
            guard $ p /= entrance
            dir <- [minBound .. maxBound]
            guard $ fst $ moveRecIdx size dir (MundaneIdx p)
            pure (d, MundaneIdx p, dir)
    pure (MundaneIdx entrance, exits)
  where
    size = maybe 0 Box.width $ G.box mundane

    entrances = do
        Box.Box (V2 x0 y0) (V2 x1 y1) <- maybeToList $ G.box mundane
        p <- [V2 x y0 | x <- [x0 .. x1]] ++ [V2 x y1 | x <- [x0 .. x1]] ++
            [V2 x0 y | y <- [y0 .. y1]] ++ [V2 x1 y | y <- [y0 .. y1]]
        Empty <- maybeToList $ M.lookup p mundane
        _ <- maybeToList $ entranceToExit p
        pure p

    entranceToExit p = listToMaybe $ do
        q <- G.neighbours p
        guard $ not $ q `M.member` mundane
        pure q

recursiveDistances
    :: forall n. (RoomID -> EntranceToExit n) -> Room -> EntranceToExit ('S n)
recursiveDistances lower (Room _ recursive _) = M.fromList $ do
    entrance <- entrances
    let exits :: [(Int, RecIdx ('S n), G.Dir)]
        exits = do
            (p, d) <- M.toList $ Dijkstra.distances $ Dijkstra.dijkstra Dijkstra.defaultOptions
                { Dijkstra.start = S.singleton entrance
                , Dijkstra.neighbours = \(RecursiveIdx p r) -> do
                    roomID <- maybeToList $ M.lookup p recursive
                    roomExits <- maybeToList $ M.lookup r (lower roomID)
                    (d, roomExit, dir) <- roomExits
                    let (carry, q) = moveRecIdx size dir (RecursiveIdx p roomExit)
                    pure $ if carry
                        then (d, RecursiveIdx p roomExit)
                        else (d + 1, q)
                }
            guard $ p /= entrance
            dir <- [minBound .. maxBound]
            guard $ fst $ moveRecIdx size dir p
            pure (d, p, dir)
    guard $ not $ null exits
    pure (entrance, exits)
  where
    size = maybe 0 Box.width $ G.box recursive

    entrances :: [RecIdx ('S n)]
    entrances = do
        (roomPos, r) <- M.toList recursive
        entrance <- M.keys $ lower r  -- Can be faster, we are filtering out a lot
        let p = RecursiveIdx roomPos entrance
        dir <- [minBound .. maxBound]
        guard $ fst $ moveRecIdx size dir p
        pure p

main :: IO ()
main = pureMain $ \str -> do
    rooms <- NP.runParser parseRooms str
    let room = rooms M.! 'T'
        size = roomSize room
    -- traceM (show room)
    -- traceM (show (mundaneDistances2 room))
    -- traceM (show (recursiveDistances2 lower room))
    let distances0 = fmap mundaneDistances rooms
        distances1 = fmap
            (recursiveDistances (\r -> fromMaybe M.empty (M.lookup r distances0)))
            rooms
        distances2 = fmap
            (recursiveDistances (\r -> fromMaybe M.empty (M.lookup r distances1)))
            rooms
        distances3 = fmap
            (recursiveDistances (\r -> fromMaybe M.empty (M.lookup r distances2)))
            rooms
        distances4 = fmap
            (recursiveDistances (\r -> fromMaybe M.empty (M.lookup r distances3)))
            rooms
        distances5 = fmap
            (recursiveDistances (\r -> fromMaybe M.empty (M.lookup r distances4)))
            rooms
        distances6 = fmap
            (recursiveDistances (\r -> fromMaybe M.empty (M.lookup r distances5)))
            rooms
        distances7 = fmap
            (recursiveDistances (\r -> fromMaybe M.empty (M.lookup r distances6)))
            rooms
        distances8 = fmap
            (recursiveDistances (\r -> fromMaybe M.empty (M.lookup r distances7)))
            rooms
        distances9 = fmap
            (recursiveDistances (\r -> fromMaybe M.empty (M.lookup r distances8)))
            rooms
    let finalDistances = distances9
        part1 = minimum $ do
            (p, exits) <- M.toList $ finalDistances M.! 'T'
            (d, q, _) <- exits
            guard $ fst $ moveRecIdx size G.L p
            guard $ fst $ moveRecIdx size G.R q
            pure d

    pure
        ( pure part1
        , pure "world"
        )
