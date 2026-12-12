{-# LANGUAGE OverloadedStrings #-}

module Data.MusicXML.Viridis
  ( viridisPalette,
    viridisColor,
  )
where

import Data.Text (Text)
import qualified Data.Vector as V

viridisPalette :: V.Vector Text
viridisPalette =
  V.fromList
    [ "#440154",
      "#481567",
      "#482677",
      "#453781",
      "#3f4a8a",
      "#39568c",
      "#31688e",
      "#2d708e",
      "#287d8e",
      "#238a8d",
      "#1f968b",
      "#20a387",
      "#29af7f",
      "#3cbb75",
      "#55c667",
      "#73d055",
      "#95d840",
      "#b8de29",
      "#dce319",
      "#fde725"
    ]

viridisColor :: Int -> Text
viridisColor idx
  | V.null viridisPalette = "#000000"
  | otherwise =
      let paletteIndex = idx `mod` V.length viridisPalette
       in viridisPalette V.! paletteIndex
