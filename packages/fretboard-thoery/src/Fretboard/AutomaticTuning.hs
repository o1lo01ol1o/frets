{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}

module Fretboard.AutomaticTuning where

import Data.HarmonicAnalysis.Types
  ( FunctionalHarmonyAnnotation (..),
    HarmonicStep (..),
    modePitchClasses,
  )
import Data.List (maximumBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Mod (Mod)
import Data.Ord (comparing)
import Data.Set (Set)
import qualified Data.Set as Set
import Fretboard
  ( Fretboard (..),
    Fretting,
    optimizeFrettings,
  )
import Modulation
  ( Chromatic (..),
    LocalInterpretation (..),
    toLocalInterpretation,
    transposeChromatic,
    transposition,
  )

data TuningWeightConfig = TuningWeightConfig
  { twcStackWeight :: !Double,
    twcScaleWeight :: !Double
  }
  deriving (Eq, Show)

defaultTuningWeightConfig :: TuningWeightConfig
defaultTuningWeightConfig = TuningWeightConfig {twcStackWeight = 1, twcScaleWeight = 0}

-- | Analyzes the harmonic progression and suggests an optimal tuning and associated frettings.
-- The logic heuristic tries to maximize the occurrence of open strings matching
-- common pitch classes in the progression, by retuning standard strings
-- within a +/- 2 semitone range.
findOptimalTuningAndFrettings :: Int -> TuningWeightConfig -> Fretboard -> [HarmonicStep] -> (Fretboard, [Fretting])
findOptimalTuningAndFrettings k weightConfig baseFretboard steps =
  let -- 1. Calculate weights for each pitch class based on the progression
      weights = calculatePitchWeights weightConfig steps

      -- 2. Determine the optimal tuning based on weights and standard tuning constraints
      optimalTuning = suggestTuning baseFretboard weights

      -- 3. Convert steps to chromatic sets for the fretboard optimizer
      chromaticSets = map stepToChromaticSet steps

      -- 4. Find optimal frettings using the generated tuning
      -- optimizeFrettings signature: Int -> Fretboard -> [Set Chromatic] -> [Fretting]
      frettings = optimizeFrettings k optimalTuning chromaticSets
   in (optimalTuning, frettings)

-- | Calculate frequency/importance weights for each chromatic pitch class.
calculatePitchWeights :: TuningWeightConfig -> [HarmonicStep] -> Map Chromatic Double
calculatePitchWeights
  TuningWeightConfig
    { twcStackWeight = stackWeight,
      twcScaleWeight = scaleWeight
    }
  steps =
  let stackContribution
        | stackWeight <= 0 = Map.empty
        | otherwise = Map.map (* stackWeight) (foldr accumulateStack Map.empty steps)
      scaleContribution
        | scaleWeight <= 0 = Map.empty
        | otherwise = Map.map (* scaleWeight) (foldr accumulateScale Map.empty steps)
   in Map.unionWith (+) stackContribution scaleContribution
  where
    accumulateStack :: HarmonicStep -> Map Chromatic Double -> Map Chromatic Double
    accumulateStack step acc =
      let pcs = stepPitchClasses step
          -- Convert Mod 12 to Chromatic
          chromatics = Set.map (toLocalInterpretation :: Mod 12 -> Chromatic) pcs
       in Set.foldr (\c m -> Map.insertWith (+) c 1.0 m) acc chromatics

    accumulateScale :: HarmonicStep -> Map Chromatic Double -> Map Chromatic Double
    accumulateScale
      HarmonicStep
        { stepHarmony =
            FunctionalHarmonyAnnotation
              { annotationMode = mode,
                annotationKeyCenter = keyCenter
              }
        }
      acc =
      let scaleNotes =
            fmap
              (toLocalInterpretation :: Mod 12 -> Chromatic)
              (modePitchClasses mode keyCenter)
       in foldr (\c m -> Map.insertWith (+) c 1.0 m) acc scaleNotes

-- | Suggests a tuning by adjusting standard tuning strings to nearby high-weight pitch classes.
suggestTuning :: Fretboard -> Map Chromatic Double -> Fretboard
suggestTuning baseFretboard weights =
  let baseTuning = tuning baseFretboard
      newTuning = map findBestString baseTuning
   in Fretboard {numStrings = length newTuning, tuning = newTuning}
  where
    findBestString :: Chromatic -> Chromatic
    findBestString openString =
      let offsets :: [Int]
          offsets = [-2 .. 2]
          candidates =
            [ transposeChromatic openString (transposition (fromIntegral offset :: Mod 12))
              | offset <- offsets
            ]
          getWeight :: Chromatic -> Double
          getWeight c = fromMaybe 0.0 (Map.lookup c weights)
       in case candidates of
            [] -> openString
            _ ->
              maximumBy (comparing getWeight) candidates

stepToChromaticSet :: HarmonicStep -> Set Chromatic
stepToChromaticSet step =
  Set.map toLocalInterpretation (stepPitchClasses step)
