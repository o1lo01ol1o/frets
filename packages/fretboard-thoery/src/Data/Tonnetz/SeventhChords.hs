{-# LANGUAGE OverloadedStrings #-}

-- | The triangles and squares of seventh chords.
--
--   A corner is a seventh chord of one of the four kinds a major scale has,
--   and an edge is one voice moving a semitone or a tone.  Every triangle is
--   three chords that share a triad and every square four chords that share
--   two notes.  Chords, edges, tiles and the notes a tile holds are the
--   extracted, proved definitions of "Tonnetz.Sevenths"; this module only
--   says which tiles are drawn and where, and nothing about pitch is computed
--   here.
--
--   The chords live on a cylinder: four lines further on, the same chord
--   comes back at the same pitches.  The picture unrolls the cylinder, so a
--   drawn corner is a corner together with the line it is drawn on.
module Data.Tonnetz.SeventhChords
  ( Drawn (..),
    DrawnTile (..),
    lineLowest,
    drawnCorner,
    drawnNeighbours,
    drawnTileCorners,
    seventhTiles,
    seventhCorners,
    drawnPoint,
    drawnCoordinate,
    kindSuffix,
    computeSevenths,
  )
where

import Data.List (sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Tonnetz.AmmannBeekner
  ( TonnetzComputation (..),
    VertexNote (..),
  )
import Data.Tonnetz.Geometry (TonnetzCoordinate (..), TonnetzPoint (..))
import Data.Tonnetz.Honeycomb (keySounding, plainNote)
import Tonnetz.Register (foldNote)
import Tonnetz.Sevenths
  ( Cell (..),
    Corner (..),
    Kind (..),
    Lowest (..),
    Tile (..),
    TileShape (..),
    Voicing (..),
    cornerVoicing,
    lowestAfter,
    lowestBefore,
    neighbours,
    tileCorners,
    tileNotes,
    voicingNotes,
  )

-- | A corner as it is drawn: a kind of chord, a column, and a line.
data Drawn = Drawn
  { drawnKind :: !Kind,
    drawnColumn :: !Integer,
    drawnLine :: !Integer
  }
  deriving (Eq, Ord, Show)

-- | A tile as it is drawn: which of the five, and the column and line of its
--   first corner.
data DrawnTile = DrawnTile
  { drawnShape :: !TileShape,
    drawnTileColumn :: !Integer,
    drawnTileLine :: !Integer
  }
  deriving (Eq, Ord, Show)

-- | Which voice is lowest on a line.  A line further on, the voice below
--   takes over, and after four lines it is the same voice again.
lineLowest :: Integer -> Lowest
lineLowest line =
  case line `mod` 4 of
    0 -> RootLowest
    1 -> SeventhLowest
    2 -> FifthLowest
    _ -> ThirdLowest

-- | The line next to a line, or that line itself, on which a voice is lowest.
lineNear :: Integer -> Lowest -> Integer
lineNear line lowest
  | lowest == lowestAfter here = line + 1
  | lowest == lowestBefore here = line - 1
  | otherwise = line
  where
    here = lineLowest line

-- | The chord a drawn corner stands for.
drawnCorner :: Drawn -> Corner
drawnCorner (Drawn kind column line) = MkCorner kind (MkCell column (lineLowest line))

-- | A corner next to a drawn corner or on a tile with it, as it is drawn.
drawnNear :: Integer -> Corner -> Drawn
drawnNear line (MkCorner kind (MkCell column lowest)) =
  Drawn kind column (lineNear line lowest)

-- | The corners joined to a drawn corner by an edge.
drawnNeighbours :: Drawn -> [Drawn]
drawnNeighbours drawn =
  fmap (drawnNear (drawnLine drawn)) (neighbours (drawnCorner drawn))

-- | The corners of a drawn tile in order round it.
drawnTileCorners :: DrawnTile -> [Drawn]
drawnTileCorners (DrawnTile tile column line) =
  fmap (drawnNear line) (tileCorners (MkTile tile (MkCell column (lineLowest line))))

-- | How long one column is along a line: the distance between a chord and
--   the same chord a semitone higher.  It makes the edges about as long as
--   the edges of the four-axis tilings.
columnLength :: Double
columnLength = 2.75

-- | From a chord to the same chord a semitone higher, and from a line to the
--   next.  The lines run down and to the left, and the next line is straight
--   to the right.  The lengths and the angle are the ones for which every
--   corner sits in the middle of its neighbours and the edges are spread
--   evenly over all directions.
alongLine, acrossLines :: (Double, Double)
alongLine =
  (negate columnLength * 0.4 / sqrt 0.22, negate columnLength * sqrt (0.06 / 0.22))
acrossLines = (columnLength * sqrt 0.22, 0)

-- | Where the four kinds of chord sit along a line within a column.
alongColumn :: Kind -> Double
alongColumn HalfDiminished = -0.3
alongColumn MinorSeventh = 0
alongColumn DominantSeventh = 0.3
alongColumn MajorSeventh = 0.5

-- | Where a corner is drawn.
drawnPoint :: Drawn -> TonnetzPoint
drawnPoint (Drawn kind column line) =
  TonnetzPoint
    (along * fst alongLine + across * fst acrossLines)
    (along * snd alongLine + across * snd acrossLines)
  where
    along = fromInteger column + alongColumn kind
    across = fromInteger line

-- | A drawn corner as the four numbers the API gives every corner: its
--   column, its line, and its kind counted from 0.
drawnCoordinate :: Drawn -> TonnetzCoordinate
drawnCoordinate (Drawn kind column line) =
  TonnetzCoordinate (fromInteger column) (fromInteger line) (fromEnum' kind) 0
  where
    fromEnum' MajorSeventh = 0
    fromEnum' DominantSeventh = 1
    fromEnum' MinorSeventh = 2
    fromEnum' HalfDiminished = 3

-- | How far the board reaches to each side of its middle and above and below
--   it.
boardReach :: (Double, Double)
boardReach = (1.8 * columnLength, 1.35 * columnLength)

-- | The middle of the board: the major seventh chord on the base note with
--   its root lowest.
middleCorner :: Drawn
middleCorner = Drawn MajorSeventh 0 0

-- | The tiles drawn: those whose middle is within reach of the middle of the
--   board.
seventhTiles :: [DrawnTile]
seventhTiles =
  [ tile
    | column <- [negate span' .. span'],
      line <- [negate span' .. span'],
      shape <- [TriangleBelow, TriangleAbove, SquareOfFifth, SquareOfThird, SquareOfRoots],
      let tile = DrawnTile shape column line,
      within (middleOf (fmap drawnPoint (drawnTileCorners tile)))
  ]
  where
    span' = 24
    TonnetzPoint middleX middleY = drawnPoint middleCorner
    within (TonnetzPoint x y) =
      abs (x - middleX) <= fst boardReach && abs (y - middleY) <= snd boardReach

middleOf :: [TonnetzPoint] -> TonnetzPoint
middleOf points =
  TonnetzPoint (mean tpX) (mean tpY)
  where
    mean part = sum (fmap part points) / fromIntegral (length points)

-- | The corners of the drawn tiles.
seventhCorners :: [Drawn]
seventhCorners = Set.toList (Set.fromList (concatMap drawnTileCorners seventhTiles))

-- | What follows the root's letter in the name of a chord of each kind.
kindSuffix :: Kind -> Text
kindSuffix MajorSeventh = "maj7"
kindSuffix DominantSeventh = "7"
kindSuffix MinorSeventh = "m7"
kindSuffix HalfDiminished = "ø7"

-- | The triangles and squares with the major seventh chord on the base note
--   at the middle corner.  Pressing a corner sounds its chord, four voices
--   from the lowest up, and pressing a tile sounds the notes its chords
--   share.  A note outside the piano's range is folded into it by whole
--   octaves.
computeSevenths :: Int -> TonnetzComputation
computeSevenths baseMidi =
  TonnetzComputation
    (Map.fromList [(drawnCoordinate drawn, cornerNote drawn) | drawn <- seventhCorners])
    (fmap tileKey seventhTiles)
  where
    base = toInteger baseMidi

    cornerNote drawn =
      let voicing = cornerVoicing base (drawnCorner drawn)
          root = sounded (voicingRoot voicing)
          notes = sort (fmap sounded (voicingNotes voicing))
       in (plainNote (drawnCoordinate drawn) root)
            { vnSuffix = kindSuffix (drawnKind drawn),
              vnKey = Just (keySounding [] [drawnCoordinate drawn] notes False)
            }

    tileKey drawn@(DrawnTile tile column line) =
      let corners = drawnTileCorners drawn
          notes = fmap sounded (tileNotes base (MkTile tile (MkCell column (lineLowest line))))
       in keySounding (fmap drawnPoint corners) (fmap drawnCoordinate corners) notes True

    sounded = fromInteger . foldNote
