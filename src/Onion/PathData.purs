-- | SVG path data string generation from polygon geometry.
-- |
-- | Produces the `d` attribute value for SVG `<path>` elements.
-- | Pure functions, no FFI.
module Onion.PathData
  ( pathDataOpen
  , pathDataClosed
  , showN
  ) where

import Prelude

import Data.Array as Array
import Data.Int (round, toNumber) as Int
import Data.Maybe (Maybe(..))
import Onion.Shape (Point)

-- | Number to string, truncated to 2 decimal places for compact SVG.
showN :: Number -> String
showN n =
  let scaled = Int.toNumber (Int.round (n * 100.0)) / 100.0
  in show scaled

pathDataOpen :: Array Point -> String
pathDataOpen pts = case Array.head pts of
  Nothing -> ""
  Just first ->
    "M " <> showN first.x <> " " <> showN first.y
    <> Array.foldl (\acc p -> acc <> " L " <> showN p.x <> " " <> showN p.y) "" (Array.drop 1 pts)

pathDataClosed :: Array Point -> String
pathDataClosed pts = pathDataOpen pts <> " Z"
