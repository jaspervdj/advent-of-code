import qualified AdventOfCode.Grid       as G
import qualified AdventOfCode.Bfs as Bfs
import qualified AdventOfCode.Dijkstra as Dijkstra
import Data.Maybe (fromMaybe, maybeToList, listToMaybe)
import qualified Data.Set as S
import           AdventOfCode.Main       (pureMain)
import Control.Monad (guard)
import           AdventOfCode.V2
import          qualified AdventOfCode.V2.Box as Box
import Debug.Trace
import qualified AdventOfCode.NanoParser as NP
import           Control.Applicative     (many)
import qualified Data.Map                as M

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

mundaneDistances :: Room -> M.Map (V2 Int) [(Int, V2 Int)]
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
            q <- maybeToList $ entranceToExit p
            pure (d + 1, q)
    pure (entrance, exits)
  where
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

-- TODO: currently we are using all entrances from, we need ONLY use the ones
-- at the edges of the expanded map.
recursiveDistances
    :: Int
    -> (RoomID -> M.Map (V2 Int) [(Int, V2 Int)])
    -> Room -> M.Map (V2 Int) [(Int, V2 Int)]
recursiveDistances lowerSize lower room@(Room _ recursive _) = M.fromList $ do
    entrance <- entrances
    let exits :: [(Int, V2 Int)]
        exits = do
            (p, d) <- M.toList $ Dijkstra.distances $ Dijkstra.dijkstra Dijkstra.defaultOptions
                { Dijkstra.start = S.singleton entrance
                , Dijkstra.neighbours = \(V2 x y) -> do
                    let (roomX, offsetX) = x `divMod` size
                        (roomY, offsetY) = y `divMod` size
                    roomID <- maybeToList $ M.lookup (V2 roomX roomY) recursive
                    roomExits <- maybeToList $
                        M.lookup (V2 offsetX offsetY) (lower roomID)
                    (d, roomExit) <- roomExits
                    pure $ (d, roomExit .+. (V2 roomX roomY) .* size)
                }
            guard $ p /= entrance
            guard $
                v2X p < 0 || v2X p >= lowerSize * size ||
                v2Y p < 0 || v2Y p >= lowerSize * size
            pure (d, p)
    guard $ not $ null exits
    pure (entrance, exits)
  where
    size = maybe 0 Box.width $ G.box recursive

    entrances = do
        (roomPos, r) <- M.toList recursive
        entrance <- M.keys $ lower r  -- Can be faster, we are filtering out a lot
        guard $
            (v2X roomPos == 0         && v2X entrance == 0)        ||
            (v2X roomPos == size  - 1 && v2X entrance == size - 1) ||
            (v2Y roomPos == 0         && v2Y entrance == 0)        ||
            (v2Y roomPos == size  - 1 && v2Y entrance == size - 1)
        pure $ entrance .+. roomPos .* lowerSize

main :: IO ()
main = pureMain $ \str -> do
    rooms <- NP.runParser parseRooms str
    let room = rooms M.! 'T'
    -- traceM (show room)
    traceM (show (mundaneDistances room))
    let lower c = maybe M.empty mundaneDistances $ M.lookup c rooms
    traceM (show (recursiveDistances 5 lower room))
    pure
        ( pure "hello"
        , pure "world"
        )
