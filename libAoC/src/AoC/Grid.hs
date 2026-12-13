-- | Grid module is for handling two dimensional grids.
-- The data structure is a Map (Int, Int) a, it can contain any 
-- user defined value. The modul helps to solve problems in AoC,
-- which require some grid or map data with integer coordinates.
module AoC.Grid
(
    -- * Grid manipulation
    -- ** Types, type synonyms for grid
    Pos,
    Path,
    Grid,
    -- ** functions
    -- *** Pos and Path functions
    maxPos, minPos,
    horizontalFirst, verticalFirst, pathWith,
    -- *** grid functions
    initGrid,
    sizeGrid,
    getGridPos,
    getGridPath,
    setGridPos,
    setGridPath,
    -- todo: setGridPosWhere (f :: Pos -> (a->a) ->a)
    -- modifyGridPos (f :: a -> a)
    -- modifyGridPosWhere (f :: Pos -> (a->a) ->a)
    filterGrid,
    -- *** debug function
    printGrid,
    -- * Geometry objects
    -- ** Types, type synonyms for geometry
    Vertices,
    Segment (..),
    Edges,
    -- ** functions
    vertices,
    edges,
    numberOfVertices,
    edgesList,
    mkSegment,
    interceptSegments, getAdjacentValues
)

where

import                  AoC.Utils (between)

import qualified        Data.Map as M
import qualified        Data.Sequence as SE
import                  Data.Sequence (Seq(..), (|>))
import                  Control.Monad (foldM)
import                  Data.Foldable (toList)
import                  Data.Maybe (mapMaybe)
import                  Control.Arrow ((***))


------------------------------------------------------------------------------
-- Pos type and functions                                                  --
------------------------------------------------------------------------------
type Pos = (Int, Int)
type Path = [Pos]

maxPos :: Path -> Pos
maxPos pa = ( maximum is, maximum js) where
        (is, js) = unzip pa

minPos :: Path -> Pos
minPos pa = ( minimum is, minimum js) where
        (is, js) = unzip pa

type Step s = Pos -> Pos -> s -> (Pos, s)

horizontalFirst :: Step ()
horizontalFirst p0@(c0, r0) p@(c, r) ()
        | p0 == p = (p0, ())
        | c0 < c = ((c0 + 1, r0), ())
        | c0 > c = ((c0 - 1, r0), ())
        | r > r0 = ((c0, r0 + 1), ())
        | otherwise {-r < r0-} = ((c0, r0 - 1), ())

verticalFirst :: Step ()
verticalFirst p0@(c0, r0) p@(c, r) ()
        | p0 == p = (p0, ())
        | r0 < r = ((c0, r0 + 1), ())
        | r0 > r = ((c0, r0 - 1), ())
        | c0 < c = ((c0 + 1, r0), ())
        | otherwise {-c < c0-} = ((c0 - 1, r0), ())

pathWith :: Step s -> s -> Pos -> Pos -> Path
pathWith step s0 p0 p
        | p0 == p   = [p]
        | otherwise = p0 : pathWith step s' p' p
        where
            (p', s') = step p0 p s0



------------------------------------------------------------------------------
-- Grid type and functions                                                  --
------------------------------------------------------------------------------
type Grid a = M.Map Pos a

sizeGrid :: Grid a -> Pos
sizeGrid g = ((+1).maximum) *** ((+1).maximum) $ unzip (map fst (M.toList g))

initGrid :: Pos -> a -> Grid a
initGrid (maxcol, maxrow) a0 = M.fromList [((i,j), a0) | i<-[0..maxcol], j<-[0..maxrow]]

-- for repl, for debugging
printGrid :: (a -> Char) -> Grid a -> IO ()
printGrid sh g = mapM_ putStrLn [[c | ((r,_),a) <- M.toList g, r==j,let c=sh a]|j<-[0..fst (sizeGrid  g) - 1]]

getGridPos :: Grid a -> Pos -> Maybe a
getGridPos = flip M.lookup

-- | @'filterGrid' p g@ selects the positions in @g@ grid
-- where the @p@ predicate is True. Return value is /(Path, a)/
-- because in this abstraction Grid is a nXm contiguous discrate
-- area. The result of filtering can be noncontiguous.
filterGrid :: (a -> Bool) -> Grid a -> [(Pos, a)]
filterGrid p g = filter (\(_, a) -> p a) $ M.toList g

getGridPath :: Grid a -> Path -> Maybe [a]
getGridPath g = traverse (getGridPos g)

setGridPos :: Grid a -> Pos -> a -> Maybe (Grid a)
setGridPos g p val = if p `M.member` g
                        then Just (M.insert p val g)
                        else Nothing

-- | @'setGridPath' g p a@ set all the values of @g@ grid
-- to the constant @a@ alongside the given @p@ path.
setGridPath :: Grid a -> Path -> a -> Maybe (Grid a)
setGridPath g p val =  foldM (\ grid pos -> setGridPos grid pos val) g p

getAdjacentValues :: Pos -> Grid a -> [a]
getAdjacentValues (i,j) grid =
        mapMaybe (getGridPos grid)
        [ (i-1,j-1)
        , (i-1,j  )
        , (i-1,j+1)
        , (i  ,j+1)
        , (i+1,j+1)
        , (i+1,j  )
        , (i+1,j-1)
        , (i  ,j-1)
        ]

------------------------------------------------------------------------------
-- Polygon types and functions                                                --
------------------------------------------------------------------------------
type Vertices = Seq Pos
type Edges = Seq Segment

vertices :: [Pos] -> Vertices
vertices = SE.fromList

edges :: Vertices -> Edges
edges SE.Empty          = SE.Empty
edges (_ :<| SE.Empty)  = SE.Empty
edges v@(v0 :<| vs)     = uncurry mkSegment <$> SE.zip v (vs |> v0)

numberOfVertices :: Vertices -> Int
numberOfVertices = SE.length

edgesList :: Edges -> [Segment]
edgesList = toList

{- todo
diagonals :: Vertices -> Edges
diagonals SE.Empty                = SE.Empty
diagonals (v :<| SE.Empty)        = SE.Empty
diagonals (v :<| w :<| SE.Empty)  = SE.Empty
diagonals (v :<| w :<| z :<| vs)  =
    SE.singleton (v,z) >< SE.fromList [(v,v')| v'<-toList $ maybe SE.Empty id (dropLast vs)] >< diagonals (w <| z <| vs)
    where
        dropLast :: SE.Seq a -> Maybe (SE.Seq a)
        dropLast xs =
            case SE.viewr xs of
                SE.EmptyR    -> Nothing
                rest SE.:> _ -> Just rest
-}

------------------------------------------------------------------------------
-- Segments, vectors                                                        --
------------------------------------------------------------------------------
data Segment
    = HorizontalSegment Pos Pos
    | VerticalSegment Pos Pos
    | GeneralSegment Pos Pos
    | NullSegment Pos
        deriving (Eq, Show)

projectSegmentX :: Segment -> Segment
projectSegmentX (HorizontalSegment (x1, _) (x2, _)) = HorizontalSegment (x1, 0) (x2, 0)
projectSegmentX (GeneralSegment    (x1, _) (x2, _)) = HorizontalSegment (x1, 0) (x2, 0)
projectSegmentX (VerticalSegment   p        _)      = NullSegment p
projectSegmentX (NullSegment   p)                   = NullSegment p

projectSegmentY :: Segment -> Segment
projectSegmentY (VerticalSegment   (_, y1) (_, y2)) = VerticalSegment (0, y1) (0, y2)
projectSegmentY (GeneralSegment    (_, y1) (_, y2)) = VerticalSegment (0, y1) (0, y2)
projectSegmentY (HorizontalSegment p        _)      = NullSegment p
projectSegmentY (NullSegment p)                     = NullSegment p


mkSegment :: Pos -> Pos -> Segment
mkSegment p1@(x1, y1) p2@(x2, y2)
  | y1 == y2  = HorizontalSegment p1 p2
  | x1 == x2  = VerticalSegment p1 p2
  | p1 == p2  = NullSegment p1
  | otherwise = GeneralSegment p1 p2

interceptSegments :: Segment -> Segment -> Bool
interceptSegments (HorizontalSegment (x1, y1) (x2, _)) (HorizontalSegment (z1, w1) (z2, _))
    = y1 == w1
    && (
       min z1 z2 `between` (min x1 x2, max x1 x2)
    || max z1 z2 `between` (min x1 x2, max x1 x2)
    || min x1 x2 `between` (min z1 z2, max z1 z2)
    )

interceptSegments (VerticalSegment (x1, y1) (_, y2)) (VerticalSegment (z1, w1) (_, w2))
    = x1 == z1
    && (
       min w1 w2 `between` (min y1 y2, max y1 y2)
    || max w1 w2 `between` (min y1 y2, max y1 y2)
    || min y1 y2 `between` (min w1 w2, max w1 w2)
    )

interceptSegments (HorizontalSegment (x1, y1) (x2, _)) (VerticalSegment (z1, w1) (_, w2))
    = y1 `between` (min w1 w2, max w1 w2)
    && z1 `between` (min x1 x2, max x1 x2)

interceptSegments _ _ = undefined
