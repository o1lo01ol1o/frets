{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module Data.Tonnetz.Structures
  ( TonnetzStructure (..),
    allStructures,
    structureToText,
    structureFromText,
    intervalOptions,
    intervalOptionLabel,
    sharpsAxisLimit,
  )
where

import Control.Monad (guard)
import Data.Mod (Mod, unMod)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Map.Strict as Map
import Data.List (nub, sort)
import Data.Tonnetz.Tuning (pureOptionLabel, pureOptions)
import Tonnetz.Signature (semitonesInSharps, stepsInSharps)

data TonnetzStructure
  = TonnetzStructureClassical
  | TonnetzStructureTetrads
  | TonnetzStructureDiatonic
  | TonnetzStructureSharps
  | TonnetzStructurePure
  | TonnetzStructureGeneralizedChromatic
  | TonnetzStructureGeneralizedModal
  | -- | Major and minor triads under P, L and R, on the honeycomb.
    TonnetzStructureTriads
  | -- | The seventh chords of a major scale joined by one voice moving one
    --   step, on the triangles and squares.
    TonnetzStructureSevenths
  deriving (Eq, Ord, Enum, Bounded, Show)

allStructures :: [TonnetzStructure]
allStructures = [minBound .. maxBound]

structureToText :: TonnetzStructure -> Text
structureToText TonnetzStructureClassical = "Classical"
structureToText TonnetzStructureTetrads = "Tetrads"
structureToText TonnetzStructureDiatonic = "Diatonic"
structureToText TonnetzStructureSharps = "Sharps"
structureToText TonnetzStructurePure = "Pure"
structureToText TonnetzStructureGeneralizedChromatic = "Generalized (Chromatic)"
structureToText TonnetzStructureGeneralizedModal = "Generalized (Modal)"
structureToText TonnetzStructureTriads = "Triads"
structureToText TonnetzStructureSevenths = "Sevenths"

structureFromText :: Text -> Maybe TonnetzStructure
structureFromText txt =
  case T.toLower (T.strip txt) of
    "classical" -> Just TonnetzStructureClassical
    "tetrads" -> Just TonnetzStructureTetrads
    "diatonic" -> Just TonnetzStructureDiatonic
    "sharps" -> Just TonnetzStructureSharps
    "pure" -> Just TonnetzStructurePure
    "generalized (chromatic)" -> Just TonnetzStructureGeneralizedChromatic
    "generalized (modal)" -> Just TonnetzStructureGeneralizedModal
    "triads" -> Just TonnetzStructureTriads
    "sevenths" -> Just TonnetzStructureSevenths
    _ -> Nothing

intervalOptions ::
  TonnetzStructure ->
  [[Int]]
intervalOptions TonnetzStructureClassical = fmap tupleToIntList classicalOptions
intervalOptions TonnetzStructureTetrads = fmap tupleToIntList tetradOptions
intervalOptions TonnetzStructureDiatonic = fmap tupleToIntList diatonicOptions
intervalOptions TonnetzStructureSharps = sharpsOptions
intervalOptions TonnetzStructurePure = pureOptions
intervalOptions TonnetzStructureGeneralizedChromatic = generalizedChromaticOptions
intervalOptions TonnetzStructureGeneralizedModal = generalizedModalOptions
intervalOptions TonnetzStructureTriads = [[]]
intervalOptions TonnetzStructureSevenths = [[]]

-- | What the menu shows for a choice.  Sizes in sharps are named by what they
--   are and pure intervals by their ratios; the other structures list their
--   numbers.  Triads have one choice and no numbers: the three kinds of edge
--   are P, L and R.  Sevenths have one choice too: every edge is one voice
--   moving a semitone or a tone.
intervalOptionLabel :: TonnetzStructure -> [Int] -> Text
intervalOptionLabel TonnetzStructureSharps sizes =
  T.intercalate ", " (fmap describeSharps sizes)
intervalOptionLabel TonnetzStructurePure numbers = pureOptionLabel numbers
intervalOptionLabel TonnetzStructureTriads _ = "P, L, R"
intervalOptionLabel TonnetzStructureSevenths _ = "One voice, one step"
intervalOptionLabel _ ints =
  T.intercalate "-" (fmap (T.pack . show) ints)

-- | Choices in sharps: the stack of thirds with each axis either in the scale
--   or an exact interval, and a fourth axis that only changes the signature.
--   The first is the default: the diatonic stack with the parallel minor on
--   the fourth axis.
sharpsOptions :: [[Int]]
sharpsOptions =
  nub
    ( [inScale 6, inScale 4, inScale 2, -3]
        : [ [seventh, fifth, third, fourth]
            | fourth <- [0, 1, -1, 3, -3, exact 1],
              seventh <- [inScale 6, exact 11, exact 10],
              fifth <- [inScale 4, exact 7],
              third <- [inScale 2, exact 4, exact 3]
          ]
    )
  where
    inScale = fromInteger . stepsInSharps
    exact = fromInteger . semitonesInSharps

-- | The largest axis the API accepts, either way: an octave.
sharpsAxisLimit :: Int
sharpsAxisLimit = fromInteger (stepsInSharps 7)

describeSharps :: Int -> Text
describeSharps size
  | size == 0 = "unison"
  | size `mod` stepSize == 0 = count (size `div` stepSize) "step"
  | size `mod` semitoneSize == 0 = count (size `div` semitoneSize) "semitone"
  | size > 0 = count size "sharp"
  | otherwise = count (negate size) "flat"
  where
    stepSize = fromInteger (stepsInSharps 1)
    semitoneSize = fromInteger (semitonesInSharps 1)
    count n word =
      T.pack (show n) <> " " <> word <> (if abs n == 1 then "" else "s")

classicalOptions :: [(Mod 7, Mod 7, Mod 7, Mod 7)]
classicalOptions =
  collectUnique $ do
    a <- diatonicIntervals
    b <- diatonicIntervals
    c <- diatonicIntervals
    s <- diatonicIntervals
    let option = (a, b, c, s)
    guard (not (allEqual option))
    pure option
tetradOptions :: [(Mod 7, Mod 7, Mod 7, Mod 7)]
tetradOptions =
  collectUnique $ do
    a <- diatonicIntervals
    b <- diatonicIntervals
    c <- diatonicIntervals
    d <- diatonicIntervals
    let option = (a, b, c, d)
        signature = Set.fromList (fmap toInt [a, b, c, d])
    guard (signature == target)
    guard (not (allEqual option))
    pure option
  where
    target = Set.fromList [0, 2, 4, 6]

-- | Choices for the lattice labelled in scale steps: the stack of thirds
--   first, as the default, then every other choice.
diatonicOptions :: [(Mod 7, Mod 7, Mod 7, Mod 7)]
diatonicOptions =
  tetradOptions <> filter (`notElem` tetradOptions) classicalOptions

diatonicIntervals :: [Mod 7]
diatonicIntervals = [minBound .. maxBound]

toInt :: Mod 7 -> Int
toInt = fromIntegral . unMod

tupleToIntList :: (Mod 7, Mod 7, Mod 7, Mod 7) -> [Int]
tupleToIntList (a, b, c, d) = fmap toInt [a, b, c, d]

collectUnique :: [(Mod 7, Mod 7, Mod 7, Mod 7)] -> [(Mod 7, Mod 7, Mod 7, Mod 7)]
collectUnique =
  Map.elems
    . Map.fromListWith (\existing _ -> existing)
    . fmap (\opt -> (normalize opt, opt))
  where
    normalize (a, b, c, d) = sort (fmap toInt [a, b, c, d])

allEqual ::
  (Eq a) =>
  (a, a, a, a) ->
  Bool
allEqual (a, b, c, d) = a == b && b == c && c == d

generalizedChromaticOptions :: [[Int]]
generalizedChromaticOptions =
  [ [1, 1, 10],
    [1, 2, 9],
    [1, 3, 8],
    [1, 4, 7],
    [1, 5, 6],
    [2, 2, 8],
    [2, 3, 7],
    [2, 4, 6],
    [2, 5, 5],
    [3, 4, 5],
    [3, 3, 6],
    [4, 4, 4]
  ]

generalizedModalOptions :: [[Int]]
generalizedModalOptions =
  nub (fmap (fmap (`mod` 7)) generalizedChromaticOptions)
