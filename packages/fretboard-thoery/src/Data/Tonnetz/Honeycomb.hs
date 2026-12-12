{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The honeycomb of triads.
--
--   A corner is a major or minor triad and the three edges at it are P, L and
--   R, which do not commute.  Every hexagon is the six triads that share one
--   note.  Corners, edges, triads and that note are the extracted, proved
--   definitions of "Tonnetz.Triads"; this module only says which hexagons
--   are drawn and where, and nothing about pitch is computed here.
module Data.Tonnetz.Honeycomb
  ( honeycombRings,
    honeycombHexagons,
    honeycombCorners,
    hexagonCentre,
    cornerPoint,
    cornerCoordinate,
    computeHoneycomb,
    keySounding,
    plainNote,
  )
where

import Chord.Names (ChordName (..), chordNameFromPitchClasses)
import qualified Data.Map.Strict as Map
import Data.Mod (Mod)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Tonnetz.AmmannBeekner
  ( PolygonSummary (..),
    TonnetzComputation (..),
    VertexNote (..),
  )
import Data.Tonnetz.Geometry (TonnetzCoordinate (..), TonnetzPoint (..))
import Modulation (Chromatic, LocalInterpretation (toLocalInterpretation))
import Tonnetz.Register (foldNote)
import Tonnetz.Triads
  ( Corner (..),
    Hexagon (..),
    Triad (..),
    cornerHexagons,
    hexagonCorners,
    hexagonNote,
    triadAt,
    triadNotes,
  )

-- | How many rings of hexagons are drawn round the middle one.
honeycombRings :: Integer
honeycombRings = 3

-- | The hexagons drawn: those within 'honeycombRings' steps of the middle
--   one.  A step is to a neighbour: a column, a row, or both together.
honeycombHexagons :: [Hexagon]
honeycombHexagons =
  [ MkHexagon p q
    | p <- [negate honeycombRings .. honeycombRings],
      q <- [negate honeycombRings .. honeycombRings],
      abs (p - q) <= honeycombRings
  ]

-- | The corners of the drawn hexagons.
honeycombCorners :: [Corner]
honeycombCorners =
  Set.toList (Set.fromList (concatMap hexagonCorners honeycombHexagons))

-- | The distance between the middles of neighbouring hexagons.  It makes an
--   edge as long as the edges of the four-axis tilings.
centreSpacing :: Double
centreSpacing = sqrt 6 / 2

-- | The middle of a hexagon.  A column goes up and to the right, a row down
--   and to the right, and both together go straight to the right: major
--   thirds, minor thirds and fifths, as the classical Tonnetz is drawn.
hexagonCentre :: Hexagon -> TonnetzPoint
hexagonCentre (MkHexagon p q) =
  TonnetzPoint
    (centreSpacing * (fromInteger p + fromInteger q) / 2)
    (centreSpacing * (fromInteger p - fromInteger q) * sqrt 3 / 2)

-- | Where a corner is drawn: in the middle of the three hexagons that meet at
--   it.  The edges P are then upright, the edges L rise to the right and the
--   edges R rise to the left.
cornerPoint :: Corner -> TonnetzPoint
cornerPoint corner =
  TonnetzPoint (mean tpX) (mean tpY)
  where
    centres = fmap hexagonCentre (cornerHexagons corner)
    mean part = sum (fmap part centres) / fromIntegral (length centres)

-- | A corner as the four numbers the API gives every corner: its column, its
--   row, and 1 for a major triad or 0 for a minor one.
cornerCoordinate :: Corner -> TonnetzCoordinate
cornerCoordinate (MkCorner i j up) =
  TonnetzCoordinate (fromInteger i) (fromInteger j) (if up then 1 else 0) 0

-- | The honeycomb with the major triad on the base note at its middle corner.
--   Pressing a corner sounds its triad and pressing a hexagon sounds the note
--   its six triads share.  A note outside the piano's range is folded into it
--   by whole octaves.
computeHoneycomb :: Int -> TonnetzComputation
computeHoneycomb baseMidi =
  TonnetzComputation
    (Map.fromList [(cornerCoordinate corner, cornerNote corner) | corner <- honeycombCorners])
    (fmap hexagonKey honeycombHexagons)
  where
    base = toInteger baseMidi

    cornerNote corner =
      let triad = triadAt base corner
          root = sounded (triadRoot triad)
          notes = fmap sounded (triadNotes triad)
       in (plainNote (cornerCoordinate corner) root)
            { vnSuffix = if triadMajor triad then "" else "m",
              vnKey = Just (keySounding [] [cornerCoordinate corner] notes False)
            }

    hexagonKey hexagon =
      let corners = hexagonCorners hexagon
          note = sounded (hexagonNote base hexagon)
       in keySounding (fmap cornerPoint corners) (fmap cornerCoordinate corners) [note] True

    sounded = fromInteger . foldNote

-- | A key: where it is drawn, the corners it belongs to, what it sounds, and
--   whether those notes are its own and not one for each corner.
keySounding :: [TonnetzPoint] -> [TonnetzCoordinate] -> [Int] -> Bool -> PolygonSummary
keySounding points coordinates notes own =
  PolygonSummary
    { psFacePoints = points,
      psVertexCoords = coordinates,
      psPitchClasses = pitchClasses,
      psMidiNotes = notes,
      psCents = fmap (const 0) notes,
      psTempered = notes,
      psOwnNotes = own,
      psChordPrimary = fmap (T.pack . chordPrimary) named,
      psChordAliases = maybe [] (fmap T.pack . chordAliases) named
    }
  where
    pitchClasses = fmap pitchClassOf notes
    named = chordNameFromPitchClasses pitchClasses

plainNote :: TonnetzCoordinate -> Int -> VertexNote
plainNote coordinate midi =
  VertexNote
    { vnCoordinate = coordinate,
      vnMidi = midi,
      vnCents = 0,
      vnRatio = Nothing,
      vnTempered = midi,
      vnPitchClass = pitchClassOf midi,
      vnPitchClassName = name,
      vnNoteName = name <> T.pack (show octave),
      vnOctave = octave,
      vnSuffix = "",
      vnKey = Nothing
    }
  where
    name = pitchClassName (pitchClassOf midi)
    octave = midi `div` 12 - 1

pitchClassOf :: Int -> Int
pitchClassOf = (`mod` 12)

pitchClassName :: Int -> Text
pitchClassName n =
  let chromatic = toLocalInterpretation (fromIntegral n :: Mod 12) :: Chromatic
   in T.pack (show chromatic)
