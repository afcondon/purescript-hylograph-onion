-- | Pure SVG string helpers and shape generators.
-- |
-- | No FFI, no Effect — just functions from geometry to SVG path data
-- | strings. Used by both the library (for headless SVG generation) and
-- | the demos (for browser rendering).
module Onion.Svg
  ( Point
  , Polyline
  , Polygon
  , pathDataOpen
  , pathDataClosed
  , showN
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
  , regularPolygon
  , starShape
  , ellipseBlob
  , rotateAround
  ) where

import Prelude

import Data.Array as Array
import Data.Int (toNumber, round) as Int
import Data.Maybe (Maybe(..))
import Data.Number (pi, sin, cos) as Number

type Point = { x :: Number, y :: Number }
type Polyline = Array Point
type Polygon = Array Point

-- =============================================================================
-- Number formatting
-- =============================================================================

-- | Number to string, truncated to 2 decimal places for compact SVG.
showN :: Number -> String
showN n =
  let scaled = Int.toNumber (Int.round (n * 100.0)) / 100.0
  in show scaled

-- =============================================================================
-- SVG path data
-- =============================================================================

pathDataOpen :: Polygon -> String
pathDataOpen pts = case Array.head pts of
  Nothing -> ""
  Just first ->
    "M " <> showN first.x <> " " <> showN first.y
    <> Array.foldl (\acc p -> acc <> " L " <> showN p.x <> " " <> showN p.y) "" (Array.drop 1 pts)

pathDataClosed :: Polygon -> String
pathDataClosed pts = pathDataOpen pts <> " Z"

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

-- =============================================================================
-- Shape generators
-- =============================================================================

regularPolygon :: Number -> Number -> Number -> Int -> Polygon
regularPolygon cx cy r n =
  Array.range 0 (n - 1) <#> \i ->
    let angle = 2.0 * Number.pi * Int.toNumber i / Int.toNumber n - Number.pi / 2.0
    in { x: cx + r * Number.cos angle, y: cy + r * Number.sin angle }

starShape :: Number -> Number -> Number -> Number -> Int -> Polygon
starShape cx cy rOuter rInner points =
  Array.range 0 (points * 2 - 1) <#> \i ->
    let angle = 2.0 * Number.pi * Int.toNumber i / Int.toNumber (points * 2) - Number.pi / 2.0
        r = if i `mod` 2 == 0 then rOuter else rInner
    in { x: cx + r * Number.cos angle, y: cy + r * Number.sin angle }

-- | Generate an amorphous blob from an ellipse base with sinusoidal
-- | perturbation. Smooth, no angular artifacts.
ellipseBlob :: { x :: Number, y :: Number } -> Number -> Number -> Number -> Int -> Int
            -> { polygon :: Polygon, seed :: Int }
ellipseBlob ctr rx ry wobble nPoints seed0 =
  let p1v = phaseFromSeed seed0
      p2v = phaseFromSeed (seed0 + 7919)
      p3v = phaseFromSeed (seed0 + 104729)
      polygon = Array.range 0 (nPoints - 1) <#> \i ->
        let angle = 2.0 * Number.pi * Int.toNumber i / Int.toNumber nPoints
            perturbation = 1.0
              + wobble * 0.5 * Number.sin (2.0 * angle + p1v)
              + wobble * 0.3 * Number.sin (3.0 * angle + p2v)
              + wobble * 0.2 * Number.sin (5.0 * angle + p3v)
        in { x: ctr.x + rx * perturbation * Number.cos angle
           , y: ctr.y + ry * perturbation * Number.sin angle
           }
  in { polygon, seed: seed0 + 317 }
  where
  phaseFromSeed s =
    let s' = (s * 1103515245 + 12345) `mod` 2147483647
        a = if s' < 0 then -s' else s'
    in Int.toNumber a / 2147483647.0 * 2.0 * Number.pi

rotateAround :: Number -> Number -> Number -> Polygon -> Polygon
rotateAround cx cy angle pts = pts <#> \p ->
  let dx = p.x - cx
      dy = p.y - cy
      cosA = Number.cos angle
      sinA = Number.sin angle
  in { x: cx + dx * cosA - dy * sinA, y: cy + dx * sinA + dy * cosA }
