module Lib.Geometry (
    V2 (..),
    origin,
    manhattanDistance,
    Line (..),
    lineLength,
    overlap1D,
    overlap2D,
    Direction(..),
    directionVector
) where

data V2 = V2 { x :: Int, y :: Int }
  deriving (Show, Eq, Ord)

data Direction
  = R
  | L
  | U
  | D

directionVector :: Direction -> V2
directionVector R = V2 1 0
directionVector L = V2 (-1) 0
directionVector U = V2 0 (-1)
directionVector D = V2 0 1

instance Semigroup V2 where
  V2 a b <> V2 c d = V2 (a + c) (b + d)

instance Monoid V2 where
  mempty = origin

origin :: V2
origin = V2 0 0

manhattanDistance :: V2 -> V2 -> Int
manhattanDistance (V2 a b) (V2 c d) = abs (a - c) + abs (b - d)

data Line = Line { from :: V2, to :: V2 }
  deriving (Show, Eq)

lineLength :: Line -> Int
lineLength (Line a b) = manhattanDistance a b

overlap1D :: V2 -> V2 -> Maybe V2
overlap1D (V2 s e) (V2 s' e')
  | start <= end = Just (V2 start end)
  | otherwise    = Nothing
  where
    start = max (min s e) (min s' e')
    end   = min (max s e) (max s' e')

-- Only for horizontal and vertical lines.
-- If they share a stretch, returns its lowest point.
overlap2D :: Line -> Line -> Maybe V2
overlap2D (Line (V2 ax ay) (V2 bx by)) (Line (V2 cx cy) (V2 dx dy)) = do
  V2 x0 _ <- overlap1D (V2 ax bx) (V2 cx dx)
  V2 _ y0 <- overlap1D (V2 ay by) (V2 cy dy)
  pure (V2 x0 y0)
