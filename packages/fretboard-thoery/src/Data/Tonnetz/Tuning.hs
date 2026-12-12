{-# LANGUAGE OverloadedStrings #-}

-- | Sounding pure tuning.
--
--   A pure interval is its powers of 2, 3, 5 and 7 ('Tonnetz.Tuning', extracted
--   from Agda).  This module turns one into something an instrument can sound:
--   the equal-tempered note nearest to it and how far it lies from that note.
--   Sizes in cents are logarithms, so they are floating point; which note is
--   nearest is decided exactly, from the ratio.
module Data.Tonnetz.Tuning
  ( TunedNote (..),
    tunedNote,
    intervalRatio,
    intervalSemitones,
    nearestSemitones,
    ratioText,
    pureOptions,
    pureOptionLabel,
    pureChoice,
    pureExponentLimit,
  )
where

import Data.Ratio (denominator, numerator)
import Data.Text (Text)
import qualified Data.Text as T
import Tonnetz.Lattice (Axes4 (..), zeroAxes)
import Tonnetz.Register (foldNote)
import Tonnetz.Tuning
  ( fifth,
    foldInterval,
    harmonicSeventh,
    majorSeventh,
    majorThird,
    minorThird,
    octave,
    septimalComma,
    syntonicComma,
    temper,
  )
import Tonnetz.Walk (LatticeMap (..))

-- | A pure pitch as an instrument sounds it.
data TunedNote = TunedNote
  { -- | The equal-tempered note nearest to the pitch, in the piano's range.
    tnMidi :: !Integer,
    -- | How far the pitch lies above that note, in cents: between -50 and 50.
    tnCents :: !Double,
    -- | The pitch as a pure interval above the base note, after folding.
    tnInterval :: !(Axes4 Integer),
    -- | The note equal temperament gives the pitch: the note the same corner
    --   sounds when the commas are forgotten, moved by the same octaves as the
    --   fold ('Tonnetz.Proof.Tuning.fold-tempers').  Far from the start it
    --   lies semitones away from 'tnMidi', and it can lie outside the piano's
    --   range.
    tnTempered :: !Integer
  }
  deriving (Eq, Show)

-- | The pitch a pure interval above a base note sounds.  The nearest note is
--   folded into the piano's range and the pitch moves by the same octaves
--   ('Tonnetz.Proof.Register.fold-by-octaves'), so the distance from the note
--   is unchanged.
tunedNote :: Integer -> Axes4 Integer -> TunedNote
tunedNote base interval =
  TunedNote
    { tnMidi = foldNote note,
      tnCents = thousandths (100 * (intervalSemitones interval - fromInteger nearest)),
      tnInterval = folded,
      tnTempered = base + temper folded
    }
  where
    nearest = nearestSemitones interval
    note = base + nearest
    folded = foldInterval note interval
    thousandths x = fromInteger (round (x * 1000)) / 1000

-- | The ratio of a pure interval.
intervalRatio :: Axes4 Integer -> Rational
intervalRatio (MkAxes4 twos threes fives sevens) =
  2 ^^ twos * 3 ^^ threes * 5 ^^ fives * 7 ^^ sevens

-- | The size of a pure interval in equal-tempered semitones.
intervalSemitones :: Axes4 Integer -> Double
intervalSemitones (MkAxes4 twos threes fives sevens) =
  12
    * ( fromInteger twos
          + fromInteger threes * logBase 2 3
          + fromInteger fives * logBase 2 5
          + fromInteger sevens * logBase 2 7
      )

-- | The whole number of semitones nearest to a pure interval.  The logarithm
--   gives a first guess; the guess is then settled exactly: n is nearest when
--   the ratio lies between 2^((2n-1)/24) and 2^((2n+1)/24), which is a
--   comparison of whole-number powers.  A ratio never sits exactly halfway.
nearestSemitones :: Axes4 Integer -> Integer
nearestSemitones interval = settle (round (intervalSemitones interval))
  where
    power = intervalRatio interval ^ (24 :: Int)
    settle :: Integer -> Integer
    settle n
      | power > 2 ^^ (2 * n + 1) = settle (n + 1)
      | power < 2 ^^ (2 * n - 1) = settle (n - 1)
      | otherwise = n

-- | A ratio as text, such as @7:4@.
ratioText :: Rational -> Text
ratioText ratio =
  T.pack (show (numerator ratio)) <> ":" <> T.pack (show (denominator ratio))

-- | The choices the instrument offers, each as sixteen whole numbers: the
--   powers of 2, 3, 5 and 7 for each of the four axes in turn.  The first is
--   the default: a harmonic seventh, a fifth, a major third and a unison,
--   which equal temperament reads as the stack of thirds 10-7-4-0.
pureOptions :: [[Int]]
pureOptions =
  [ concatMap powers [seventh, fifth, third, fourth]
    | fourth <- [zeroAxes, syntonicComma, septimalComma, octave],
      seventh <- [harmonicSeventh, majorSeventh, minorSeventh],
      third <- [majorThird, minorThird, septimalMinorThird]
  ]
  where
    minorSeventh = MkAxes4 0 2 (-1) 0
    septimalMinorThird = MkAxes4 (-1) (-1) 0 1
    powers (MkAxes4 a b c d) = fmap fromInteger [a, b, c, d]

-- | What the menu shows for a choice: the ratio on each axis.
pureOptionLabel :: [Int] -> Text
pureOptionLabel numbers =
  case pureChoice numbers of
    Just (MkLatticeMap a b c d) ->
      T.intercalate ", " (fmap (ratioText . intervalRatio) [a, b, c, d])
    Nothing -> T.intercalate "-" (fmap (T.pack . show) numbers)

-- | A choice from its sixteen numbers, when each power is within the limit.
pureChoice :: [Int] -> Maybe LatticeMap
pureChoice numbers =
  case fmap toInteger numbers of
    [a1, a2, a3, a4, b1, b2, b3, b4, c1, c2, c3, c4, d1, d2, d3, d4]
      | all ((<= pureExponentLimit) . abs) numbers ->
          Just
            ( MkLatticeMap
                (MkAxes4 a1 a2 a3 a4)
                (MkAxes4 b1 b2 b3 b4)
                (MkAxes4 c1 c2 c3 c4)
                (MkAxes4 d1 d2 d3 d4)
            )
    _ -> Nothing

-- | The largest power of a prime the API accepts on an axis, either way.
pureExponentLimit :: Int
pureExponentLimit = 12
