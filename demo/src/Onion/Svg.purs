-- | SVG string helpers for demo rendering.
-- |
-- | Re-exports types and functions from the library (Onion.Shape, Onion.PathData)
-- | and adds SVG string generation functions used by the demos.
module Onion.Svg
  ( module Onion.Shape
  , module Onion.PathData
  , Polyline
  , svgRoot
  , svgRootSized
  , wcVariant
  , wcStack
  , wcStackGrad
  , plotterPath
  , plotterPolygonPath
  , plainPolygonPath
  , plainLinePath
  , renderDots
  ) where

import Prelude

import Data.Array as Array
import Onion.Shape (Point, Polygon, regularPolygon, starShape, ellipseBlob, rotateAround)
import Onion.PathData (pathDataOpen, pathDataClosed, showN)

type Polyline = Array Point

-- =============================================================================
-- SVG element constructors
-- =============================================================================

svgRoot :: String -> String
svgRoot content =
  "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 400 400\">" <> content <> "</svg>"

svgRootSized :: Number -> Number -> String -> String
svgRootSized w h content =
  "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"" <> showN w
  <> "\" height=\"" <> showN h <> "\" viewBox=\"0 0 " <> showN w <> " " <> showN h <> "\">"
  <> content <> "</svg>"

wcVariant :: String -> Number -> Polygon -> String
wcVariant fill opacity pts =
  "<path d=\"" <> pathDataClosed pts <> "\" "
  <> "fill=\"" <> fill <> "\" fill-opacity=\"" <> showN opacity <> "\" "
  <> "stroke=\"none\" />"

wcStack :: String -> Number -> Array Polygon -> String
wcStack fill opacity = Array.foldl (\acc v -> acc <> wcVariant fill opacity v) ""

wcStackGrad :: String -> Number -> Array Polygon -> String
wcStackGrad gradRef opacity = Array.foldl (\acc v -> acc <> wcVariant gradRef opacity v) ""

plotterPath :: String -> Polyline -> String
plotterPath stroke pts =
  "<path d=\"" <> pathDataOpen pts <> "\" "
  <> "fill=\"none\" stroke=\"" <> stroke <> "\" stroke-width=\"0.6\" "
  <> "stroke-linecap=\"round\" stroke-linejoin=\"round\" />"

plotterPolygonPath :: String -> Polygon -> String
plotterPolygonPath stroke pts =
  "<path d=\"" <> pathDataClosed pts <> "\" "
  <> "fill=\"none\" stroke=\"" <> stroke <> "\" stroke-width=\"0.6\" "
  <> "stroke-linecap=\"round\" stroke-linejoin=\"round\" />"

plainPolygonPath :: Polygon -> String
plainPolygonPath pts =
  "<path d=\"" <> pathDataClosed pts <> "\" "
  <> "fill=\"none\" stroke=\"#1a1612\" stroke-width=\"0.8\" />"

plainLinePath :: Polyline -> String
plainLinePath pts =
  "<path d=\"" <> pathDataOpen pts <> "\" "
  <> "fill=\"none\" stroke=\"#1a1612\" stroke-width=\"0.8\" />"

renderDots :: String -> Array Point -> String
renderDots fill pts =
  Array.foldl (\acc p ->
    acc <> "<circle cx=\"" <> showN p.x <> "\" cy=\"" <> showN p.y
    <> "\" r=\"2.5\" fill=\"" <> fill <> "\" />"
  ) "" pts
