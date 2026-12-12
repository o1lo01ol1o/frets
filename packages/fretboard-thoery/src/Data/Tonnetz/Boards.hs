{-# LANGUAGE OverloadedStrings #-}

-- | Everything the instrument can draw, and what can be put on each.
--
--   A tiling states equations between its moves, and it carries exactly the
--   musical spaces that satisfy them (@Tonnetz.Presented@ in the formal
--   layer).  The four-axis tilings state that any two moves can be made in
--   either order, so they carry the labellings that transpose.  The honeycomb
--   states that three edges, gone along twice over, return; it carries the
--   triads under P, L and R, which do not commute.  The triangles and squares
--   have corners of four kinds (@Tonnetz.Sorted@); they carry the seventh
--   chords of a major scale, joined by one voice moving one step.
module Data.Tonnetz.Boards
  ( Board (..),
    allBoards,
    defaultBoard,
    boardId,
    boardLabel,
    boardFromText,
    boardStructures,
    boardHasLevels,
  )
where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Tonnetz.Structures (TonnetzStructure (..), allStructures)
import Data.Tonnetz.Tilings
  ( TonnetzTiling,
    allTilings,
    defaultTiling,
    tilingId,
    tilingLabel,
  )

data Board
  = -- | A tiling whose corners are points of the four-axis lattice.
    BoardFourAxes !TonnetzTiling
  | -- | The honeycomb: three kinds of edge and hexagons.
    BoardHoneycomb
  | -- | The triangles and squares: four kinds of corner, nine kinds of edge.
    BoardSevenths
  deriving (Eq, Ord, Show)

allBoards :: [Board]
allBoards = fmap BoardFourAxes allTilings <> [BoardHoneycomb, BoardSevenths]

defaultBoard :: Board
defaultBoard = BoardFourAxes defaultTiling

boardId :: Board -> Text
boardId (BoardFourAxes tiling) = tilingId tiling
boardId BoardHoneycomb = "honeycomb"
boardId BoardSevenths = "triangles-and-squares"

boardLabel :: Board -> Text
boardLabel (BoardFourAxes tiling) = tilingLabel tiling
boardLabel BoardHoneycomb = "Honeycomb"
boardLabel BoardSevenths = "Triangles and Squares"

boardFromText :: Text -> Maybe Board
boardFromText raw =
  case filter ((== T.toLower (T.strip raw)) . boardId) allBoards of
    (board : _) -> Just board
    [] -> Nothing

-- | What can be put on a board.
boardStructures :: Board -> [TonnetzStructure]
boardStructures (BoardFourAxes _) =
  filter (`notElem` [TonnetzStructureTriads, TonnetzStructureSevenths]) allStructures
boardStructures BoardHoneycomb = [TonnetzStructureTriads]
boardStructures BoardSevenths = [TonnetzStructureSevenths]

-- | Whether a board can be read at other scales.
boardHasLevels :: Board -> Bool
boardHasLevels (BoardFourAxes _) = True
boardHasLevels BoardHoneycomb = False
boardHasLevels BoardSevenths = False
